(* fse.sml — Finite State Entropy (FSE) decoding for Zstandard.

   Faithful port of the FSE primitives in zstd's educational decoder:
   table construction from a normalized distribution, parsing the FSE table
   description (the forward, LSB-first probability bitstream), RLE tables, and
   the state machine used both for the sequence symbols and for the two
   interleaved states that decode FSE-compressed Huffman weights. *)

structure Fse =
struct
  open BitIo

  (* A decoding table. `symbols.(state)` gives the decoded symbol; the next
     state is `newStateBase.(state) + read(numBits.(state))`. *)
  type dtable =
    { symbols : int array, numBits : int array, newStateBase : int array,
      accuracyLog : int }

  val MAX_SYMBS = 256

  (* ---- build a decoding table from normalized frequencies (FSE_init_dtable).
     `norm.(s)` is the normalized count of symbol s, with the special value ~1
     meaning a "less than 1" probability symbol. ---- *)
  fun initDtable (norm : int array, numSymbs, accuracyLog) : dtable =
    let
      val size = pow2 accuracyLog
      val symbols = Array.array (size, 0)
      val numBits = Array.array (size, 0)
      val newStateBase = Array.array (size, 0)
      val stateDesc = Array.array (MAX_SYMBS, 0)

      (* place "less than 1" symbols at the top of the table *)
      val highThreshold = ref size
      fun placeLow s =
        if s >= numSymbs then ()
        else
          ( if Array.sub (norm, s) = ~1 then
              ( highThreshold := !highThreshold - 1;
                Array.update (symbols, !highThreshold, s);
                Array.update (stateDesc, s, 1) )
            else ();
            placeLow (s + 1) )
      val () = placeLow 0

      (* spread the remaining symbols *)
      val step = (Int.div (size, 2)) + (Int.div (size, 8)) + 3
      val mask = size - 1
      val pos = ref 0
      fun advance () =
        let
          fun go () =
            ( pos := Word.toInt (Word.andb (Word.fromInt (!pos + step), Word.fromInt mask));
              if !pos >= !highThreshold then go () else () )
        in go () end
      fun spread s =
        if s >= numSymbs then ()
        else
          let
            val c = Array.sub (norm, s)
          in
            if c <= 0 then ()
            else
              ( Array.update (stateDesc, s, c);
                let
                  fun loop i =
                    if i >= c then ()
                    else ( Array.update (symbols, !pos, s); advance (); loop (i + 1) )
                in loop 0 end );
            spread (s + 1)
          end
      val () = spread 0
      val () = if !pos <> 0 then raiseZ () else ()

      (* fill numBits / newStateBase *)
      fun fill i =
        if i >= size then ()
        else
          let
            val sym = Array.sub (symbols, i)
            val nsd = Array.sub (stateDesc, sym)
            val () = Array.update (stateDesc, sym, nsd + 1)
            val nb = accuracyLog - highestSetBit nsd
          in
            Array.update (numBits, i, nb);
            Array.update (newStateBase, i, nsd * pow2 nb - size);
            fill (i + 1)
          end
      val () = fill 0
    in
      { symbols = symbols, numBits = numBits, newStateBase = newStateBase,
        accuracyLog = accuracyLog }
    end

  (* a trivial table that always returns `symb` and consumes no bits *)
  fun initDtableRle symb : dtable =
    { symbols = Array.fromList [symb], numBits = Array.fromList [0],
      newStateBase = Array.fromList [0], accuracyLog = 0 }

  (* ---- parse an FSE table description (forward, little-endian bitstream) and
     build its decoding table (FSE_decode_header). ---- *)
  fun decodeHeader (in0 : istream) maxAccuracyLog : dtable =
    let
      val accuracyLog = 5 + readBits in0 4
      val () = if accuracyLog > maxAccuracyLog then raiseZ () else ()
      val freqs = Array.array (MAX_SYMBS, 0)
      val remaining = ref (pow2 accuracyLog)
      val symb = ref 0
      fun loop () =
        if not (!remaining > 0 andalso !symb < MAX_SYMBS) then ()
        else
          let
            val bits = highestSetBit (!remaining + 1) + 1
            val v0 = readBits in0 bits
            val lowerMask = pow2 (bits - 1) - 1
            val threshold = pow2 bits - 1 - (!remaining + 1)
            val v =
              if lowMask (v0, bits - 1) < threshold
              then ( rewindBits in0 1; lowMask (v0, bits - 1) )
              else if v0 > lowerMask then v0 - threshold
              else v0
            val proba = v - 1
            val () = remaining := !remaining - (if proba < 0 then ~proba else proba)
            val () = Array.update (freqs, !symb, proba)
            val () = symb := !symb + 1
            val () =
              if proba = 0 then
                let
                  fun runLoop rep =
                    let
                      fun fillZeros i =
                        if i >= rep orelse !symb >= MAX_SYMBS then ()
                        else ( Array.update (freqs, !symb, 0); symb := !symb + 1; fillZeros (i + 1) )
                      val () = fillZeros 0
                    in
                      if rep = 3 then runLoop (readBits in0 2) else ()
                    end
                in runLoop (readBits in0 2) end
              else ()
          in
            loop ()
          end
      val () = loop ()
      val () = alignStream in0
      val () = if !remaining <> 0 orelse !symb >= MAX_SYMBS then raiseZ () else ()
    in
      initDtable (freqs, !symb, accuracyLog)
    end

  (* ---- state machine over the reverse bitstream (data, base, offset ref) ---- *)
  fun peekSymbol ({ symbols, ... } : dtable, state) = Array.sub (symbols, state)

  fun updateState ({ numBits, newStateBase, ... } : dtable, data, base, state, offset) =
    let
      val bits = Array.sub (numBits, !state)
      val rest = streamReadBits (data, base, bits, offset)
    in
      state := Array.sub (newStateBase, !state) + rest
    end

  fun decodeSymbol (dt, data, base, state, offset) =
    let val symb = peekSymbol (dt, !state)
    in updateState (dt, data, base, state, offset); symb end

  fun initState ({ accuracyLog, ... } : dtable, data, base, state, offset) =
    state := streamReadBits (data, base, accuracyLog, offset)

  (* ---- two interleaved states sharing one table; used for the FSE-compressed
     Huffman weights. Returns (weights, count). `in0` is positioned at the
     start of the reverse stream; its remaining bytes form the stream
     (FSE_decompress_interleaved2). ---- *)
  fun decompressInterleaved2 (dt : dtable) (in0 as { data, ... } : istream) =
    let
      val len = istreamLen in0
      val base = getReadPtr in0 len
      val offset = ref (reverseInit (data, base, len))
      val state1 = ref 0
      val state2 = ref 0
      val () = initState (dt, data, base, state1, offset)
      val () = initState (dt, data, base, state2, offset)
      val weights = Array.array (MAX_SYMBS + 1, 0)
      val n = ref 0
      (* 256 symbols at most, and the weight of the last one is implied. This
         also ends a table whose states consume no bits. *)
      fun put v =
        if !n >= MAX_SYMBS - 1 then raiseZ ()
        else ( Array.update (weights, !n, v); n := !n + 1 )
      fun loop () =
        ( put (decodeSymbol (dt, data, base, state1, offset));
          if !offset < 0 then put (peekSymbol (dt, !state2))
          else
            ( put (decodeSymbol (dt, data, base, state2, offset));
              if !offset < 0 then put (peekSymbol (dt, !state1))
              else loop () ) )
      val () = loop ()
    in
      (weights, !n)
    end
end
