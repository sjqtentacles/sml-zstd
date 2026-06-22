(* huff.sml — Huffman decoding for Zstandard literals.

   Faithful port of the Huffman primitives in zstd's educational decoder:
   building a canonical decoding table from bit-lengths or from the Zstandard
   weight representation, parsing the Huffman tree description (direct or
   FSE-compressed weights), and decoding the 1- and 4-stream reverse Huffman
   bitstreams. *)

structure Huff =
struct
  open BitIo

  type dtable = { symbols : int array, numBits : int array, maxBits : int }

  val HUF_MAX_BITS = 16
  val HUF_MAX_SYMBS = 256

  (* build a canonical Huffman decoding table from per-symbol bit-lengths
     (HUF_init_dtable) *)
  fun initDtable (bits : int array, numSymbs) : dtable =
    let
      val rankCount = Array.array (HUF_MAX_BITS + 1, 0)
      val maxBits = ref 0
      fun scan i =
        if i >= numSymbs then ()
        else
          let val b = Array.sub (bits, i)
          in
            if b > HUF_MAX_BITS then raiseZ () else ();
            if b > !maxBits then maxBits := b else ();
            Array.update (rankCount, b, Array.sub (rankCount, b) + 1);
            scan (i + 1)
          end
      val () = scan 0
      val mb = !maxBits
      val tableSize = pow2 mb
      val symbols = Array.array (tableSize, 0)
      val numBits = Array.array (tableSize, 0)
      val rankIdx = Array.array (HUF_MAX_BITS + 1, 0)
      val () = Array.update (rankIdx, mb, 0)
      fun fillRanks i =
        if i < 1 then ()
        else
          let
            val start = Array.sub (rankIdx, i)
            val next = start + Array.sub (rankCount, i) * pow2 (mb - i)
            val () = Array.update (rankIdx, i - 1, next)
            fun setBits k = if k >= next then ()
                            else ( Array.update (numBits, k, i); setBits (k + 1) )
            val () = setBits start
          in
            fillRanks (i - 1)
          end
      val () = fillRanks mb
      val () = if Array.sub (rankIdx, 0) <> tableSize then raiseZ () else ()
      fun place i =
        if i >= numSymbs then ()
        else
          let val b = Array.sub (bits, i)
          in
            ( if b <> 0 then
                let
                  val code = Array.sub (rankIdx, b)
                  val len = pow2 (mb - b)
                  fun setSym k = if k >= code + len then ()
                                 else ( Array.update (symbols, k, i); setSym (k + 1) )
                  val () = setSym code
                in Array.update (rankIdx, b, code + len) end
              else () );
            place (i + 1)
          end
      val () = place 0
    in
      { symbols = symbols, numBits = numBits, maxBits = mb }
    end

  (* build a decoding table from the Zstandard weight representation
     (HUF_init_dtable_usingweights). The last weight is implied. *)
  fun initDtableUsingWeights (weights : int array, numSymbs) : dtable =
    let
      val () = if numSymbs + 1 > HUF_MAX_SYMBS then raiseZ () else ()
      val bits = Array.array (HUF_MAX_SYMBS, 0)
      val weightSum = ref 0
      fun sumLoop i =
        if i >= numSymbs then ()
        else
          let val w = Array.sub (weights, i)
          in
            if w > HUF_MAX_BITS then raiseZ () else ();
            weightSum := !weightSum + (if w > 0 then pow2 (w - 1) else 0);
            sumLoop (i + 1)
          end
      val () = sumLoop 0
      val maxBits = highestSetBit (!weightSum) + 1
      val leftOver = pow2 maxBits - !weightSum
      val () =
        if leftOver <= 0 then raiseZ ()
        else if Word.toInt (Word.andb (Word.fromInt leftOver, Word.fromInt (leftOver - 1))) <> 0
        then raiseZ () else ()
      val lastWeight = highestSetBit leftOver + 1
      fun fillBits i =
        if i >= numSymbs then ()
        else
          let val w = Array.sub (weights, i)
          in Array.update (bits, i, if w > 0 then maxBits + 1 - w else 0); fillBits (i + 1) end
      val () = fillBits 0
      val () = Array.update (bits, numSymbs, maxBits + 1 - lastWeight)
    in
      initDtable (bits, numSymbs + 1)
    end

  (* parse the Huffman tree description from `in0` and build a table
     (decode_huf_table). Uses FSE for the compressed-weights case. *)
  fun decodeTable (in0 : istream) : dtable =
    let
      val header = readBits in0 8
      val weights = Array.array (HUF_MAX_SYMBS, 0)
    in
      if header >= 128 then
        let
          val numSymbs = header - 127
          val nbytes = (numSymbs + 1) div 2
          val base = getReadPtr in0 nbytes
          fun loop i =
            if i >= numSymbs then ()
            else
              let val byte = byteAt (#data in0, base + i div 2)
              in
                Array.update (weights, i,
                  if i mod 2 = 0 then Word.toInt (Word.>> (Word.fromInt byte, 0w4))
                  else Word.toInt (Word.andb (Word.fromInt byte, 0wxF)));
                loop (i + 1)
              end
          val () = loop 0
        in
          initDtableUsingWeights (weights, numSymbs)
        end
      else
        let
          val sub = subIstream in0 header
          val dt = Fse.decodeHeader sub 7
          val (w, cnt) = Fse.decompressInterleaved2 dt sub
        in
          initDtableUsingWeights (w, cnt)
        end
    end

  (* ---- reverse Huffman stream decoding ---- *)
  fun initState ({ maxBits, ... } : dtable, data, base, state, offset) =
    state := streamReadBits (data, base, maxBits, offset)

  fun decodeSymbol ({ symbols, numBits, maxBits } : dtable, data, base, state, offset) =
    let
      val symb = Array.sub (symbols, !state)
      val bits = Array.sub (numBits, !state)
      val rest = streamReadBits (data, base, bits, offset)
      val mask = pow2 maxBits - 1
    in
      state := Word.toInt (Word.andb
                 (Word.fromInt (Word.toInt (Word.<< (Word.fromInt (!state), Word.fromInt bits)) + rest),
                  Word.fromInt mask));
      symb
    end

  (* decode one Huffman stream over [base, base+len), appending to `out`;
     returns the number of symbols written (HUF_decompress_1stream) *)
  fun decompress1stream (dt as { maxBits, ... } : dtable) (out : ostream) (data, base, len) =
    let
      val () = if len = 0 then raiseZ () else ()
      val offset = ref (reverseInit (data, base, len))
      val state = ref 0
      val () = initState (dt, data, base, state, offset)
      val count = ref 0
      fun loop () =
        if !offset > ~maxBits then
          ( pushInt out (decodeSymbol (dt, data, base, state, offset));
            count := !count + 1; loop () )
        else ()
      val () = loop ()
      val () = if !offset <> ~maxBits then raiseZ () else ()
    in
      !count
    end

  (* decode the 4-stream layout (jump table + 4 streams)
     (HUF_decompress_4stream) *)
  fun decompress4stream (dt : dtable) (out : ostream) (in0 as { data, ... } : istream) =
    let
      val csize1 = readBits in0 16
      val csize2 = readBits in0 16
      val csize3 = readBits in0 16
      val base1 = getReadPtr in0 csize1
      val base2 = getReadPtr in0 csize2
      val base3 = getReadPtr in0 csize3
      val len4 = istreamLen in0
      val base4 = getReadPtr in0 len4
      val n1 = decompress1stream dt out (data, base1, csize1)
      val n2 = decompress1stream dt out (data, base2, csize2)
      val n3 = decompress1stream dt out (data, base3, csize3)
      val n4 = decompress1stream dt out (data, base4, len4)
    in
      n1 + n2 + n3 + n4
    end
end
