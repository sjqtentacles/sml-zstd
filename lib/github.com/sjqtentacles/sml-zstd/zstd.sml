(* zstd.sml — Zstandard (RFC 8878) frame de/compression in pure SML.

   The decoder is a faithful port of zstd's official educational decoder
   (doc/educational_decoder/zstd_decompress.c), built on the FSE / Huffman /
   bitstream primitives in fse.sml, huff.sml and bitio.sml. It implements:

     - the frame header (descriptor, window descriptor, dictionary-id rules,
       frame content size);
     - block framing: Raw, RLE and Compressed blocks, with the last-block flag;
     - the literals section: Raw, RLE, Compressed (Huffman) and Treeless
       (reused Huffman tree), with 1- and 4-stream layouts;
     - the sequences section: FSE-coded literal-length / match-length / offset
       codes (Predefined, RLE, FSE_Compressed and Repeat modes), interleaved
       with raw additional bits in a single reverse bitstream;
     - sequence execution with the three recent "repeat offsets".

   Dictionaries and content-checksum verification are not supported (a
   dictionary-dependent frame raises `Zstd`; a present checksum is skipped).

   The compressor wraps the input in a valid frame of uncompressed Raw_Blocks. *)
structure Zstd :> ZSTD =
struct
  open BitIo

  exception Zstd = ZErr.Zstd

  structure W8V = Word8Vector

  fun arr (l : int list) = Array.fromList l

  (* ============================ constants ================================ *)
  val LL_BASE = arr
    [0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,
     16,18,20,22,24,28,32,40,48,64,128,256,512,1024,2048,4096,
     8192,16384,32768,65536]
  val LL_EXTRA = arr
    [0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     1,1,1,1,2,2,3,3,4,6,7,8,9,10,11,12,13,14,15,16]

  val ML_BASE = arr
    [3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,28,
     29,30,31,32,33,34,35,37,39,41,43,47,51,59,67,83,99,131,259,515,1027,2051,
     4099,8195,16387,32771,65539]
  val ML_EXTRA = arr
    [0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     1,1,1,1,2,2,3,3,4,4,5,7,8,9,10,11,12,13,14,15,16]

  val LL_DEFAULT = arr
    [4,3,2,2,2,2,2,2,2,2,2,2,2,1,1,1,2,2,2,2,2,2,2,2,2,3,2,1,1,1,1,1,~1,~1,~1,~1]
  val OF_DEFAULT = arr
    [1,1,1,1,1,1,2,2,2,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,~1,~1,~1,~1,~1]
  val ML_DEFAULT = arr
    [1,4,3,2,2,2,2,2,2,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,
     1,1,1,1,1,1,1,1,1,1,~1,~1,~1,~1,~1,~1,~1]

  val BLOCK_SIZE_MAX = 128 * 1024

  (* ============================== context ================================ *)
  type ctx =
    { out      : ostream,
      huff     : Huff.dtable option ref,
      ll       : Fse.dtable option ref,
      ml       : Fse.dtable option ref,
      ofTbl    : Fse.dtable option ref,
      rep      : int array }

  (* =========================== sequences ================================= *)
  fun decodeSeqTable (tblRef, strm, defaultDist, accuracy, maxAcc, mode) =
    case mode of
        0 => tblRef := SOME (Fse.initDtable (defaultDist, Array.length defaultDist, accuracy))
      | 1 => tblRef := SOME (Fse.initDtableRle (readByte strm))
      | 2 => tblRef := SOME (Fse.decodeHeader strm maxAcc)
      | 3 => (case !tblRef of NONE => raise Zstd | SOME _ => ())
      | _ => raise Zstd

  (* returns an array of (literal_length, match_length, offset_value) *)
  fun decompressSequences (ctx : ctx, strm : istream, numSeq) =
    let
      val modes = readByte strm
      val () = if modes mod 4 <> 0 then raise Zstd else ()
      val llMode = (modes div 64) mod 4
      val ofMode = (modes div 16) mod 4
      val mlMode = (modes div 4) mod 4
      val () = decodeSeqTable (#ll ctx, strm, LL_DEFAULT, 6, 9, llMode)
      val () = decodeSeqTable (#ofTbl ctx, strm, OF_DEFAULT, 5, 8, ofMode)
      val () = decodeSeqTable (#ml ctx, strm, ML_DEFAULT, 6, 9, mlMode)

      val data = #data strm
      val len = istreamLen strm
      val base = getReadPtr strm len
      val offset = ref (reverseInit (data, base, len))

      val llt = valOf (!(#ll ctx))
      val oft = valOf (!(#ofTbl ctx))
      val mlt = valOf (!(#ml ctx))
      val llState = ref 0 and ofState = ref 0 and mlState = ref 0
      val () = Fse.initState (llt, data, base, llState, offset)
      val () = Fse.initState (oft, data, base, ofState, offset)
      val () = Fse.initState (mlt, data, base, mlState, offset)

      val seqs = Array.array (numSeq, (0, 0, 0))
      fun loop i =
        if i >= numSeq then ()
        else
          let
            val last = (i = numSeq - 1)
            val ofCode = Fse.peekSymbol (oft, !ofState)
            val llCode = Fse.peekSymbol (llt, !llState)
            val mlCode = Fse.peekSymbol (mlt, !mlState)
            val () = if llCode > 35 orelse mlCode > 52 then raise Zstd else ()
            (* offsets beyond 2^30 don't fit MLton's 32-bit int *)
            val () = if ofCode > 30 then raise Zstd else ()
            val offVal = pow2 ofCode + streamReadBits (data, base, ofCode, offset)
            val matchLen =
              Array.sub (ML_BASE, mlCode)
              + streamReadBits (data, base, Array.sub (ML_EXTRA, mlCode), offset)
            val litLen =
              Array.sub (LL_BASE, llCode)
              + streamReadBits (data, base, Array.sub (LL_EXTRA, llCode), offset)
            val () =
              if not last then
                ( Fse.updateState (llt, data, base, llState, offset);
                  Fse.updateState (mlt, data, base, mlState, offset);
                  Fse.updateState (oft, data, base, ofState, offset) )
              else ()
          in
            Array.update (seqs, i, (litLen, matchLen, offVal));
            loop (i + 1)
          end
      val () = loop 0
      val () = if !offset <> 0 then raise Zstd else ()
    in
      seqs
    end

  fun decodeSequences (ctx : ctx, strm : istream) =
    let
      val header = readByte strm
      val num =
        if header < 128 then header
        else if header < 255 then ((header - 128) * 256) + readByte strm
        else let val b1 = readByte strm val b2 = readByte strm
             in b1 + b2 * 256 + 0x7F00 end
    in
      if num = 0 then Array.fromList []
      else decompressSequences (ctx, strm, num)
    end

  (* =========================== literals ================================== *)
  fun decodeLiteralsSimple (strm : istream, blockType, sizeFormat) =
    let
      val data = #data strm
      val size =
        case sizeFormat of
            0 => (rewindBits strm 1; readBits strm 5)
          | 2 => (rewindBits strm 1; readBits strm 5)
          | 1 => readBits strm 12
          | 3 => readBits strm 20
          | _ => raise Zstd
      val () = if size > BLOCK_SIZE_MAX then raise Zstd else ()
    in
      case blockType of
          0 => let val base = getReadPtr strm size
               in W8V.tabulate (size, fn i => W8V.sub (data, base + i)) end
        | 1 => let val b = Word8.fromInt (readByte strm)
               in W8V.tabulate (size, fn _ => b) end
        | _ => raise Zstd
    end

  fun decodeLiteralsCompressed (ctx : ctx, strm : istream, blockType, sizeFormat) =
    let
      val (regen, csize, numStreams) =
        case sizeFormat of
            0 => let val r = readBits strm 10 val c = readBits strm 10 in (r, c, 1) end
          | 1 => let val r = readBits strm 10 val c = readBits strm 10 in (r, c, 4) end
          | 2 => let val r = readBits strm 14 val c = readBits strm 14 in (r, c, 4) end
          | 3 => let val r = readBits strm 18 val c = readBits strm 18 in (r, c, 4) end
          | _ => raise Zstd
      val () = if regen > BLOCK_SIZE_MAX then raise Zstd else ()
      val litOut = makeOstream ()
      val hufSub = subIstream strm csize
      val () =
        if blockType = 2 then (#huff ctx) := SOME (Huff.decodeTable hufSub)
        else (case !(#huff ctx) of NONE => raise Zstd | _ => ())
      val huff = valOf (!(#huff ctx))
      val nsym =
        if numStreams = 1 then
          let
            val len = istreamLen hufSub
            val base = getReadPtr hufSub len
          in
            Huff.decompress1stream huff litOut (#data hufSub, base, len)
          end
        else
          Huff.decompress4stream huff litOut hufSub
      val () = if nsym <> regen then raise Zstd else ()
    in
      toVector litOut
    end

  fun decodeLiterals (ctx : ctx, strm : istream) =
    let
      val blockType = readBits strm 2
      val sizeFormat = readBits strm 2
    in
      if blockType <= 1 then decodeLiteralsSimple (strm, blockType, sizeFormat)
      else decodeLiteralsCompressed (ctx, strm, blockType, sizeFormat)
    end

  (* ======================= sequence execution =========================== *)
  fun executeSequences (ctx : ctx, literals : W8V.vector, seqs) =
    let
      val out = #out ctx
      val rep = #rep ctx
      val litTotal = W8V.length literals
      val litPos = ref 0

      fun copyLiterals n =
        if n > litTotal - !litPos then raise Zstd
        else
          ( let
              fun loop i =
                if i >= n then ()
                else ( pushByte out (W8V.sub (literals, !litPos + i)); loop (i + 1) )
            in loop 0 end;
            litPos := !litPos + n )

      fun computeOffset (offVal, ll) =
        if offVal <= 3 then
          let
            val idx = (offVal - 1) + (if ll = 0 then 1 else 0)
          in
            if idx = 0 then Array.sub (rep, 0)
            else
              let
                val offset = if idx < 3 then Array.sub (rep, idx) else Array.sub (rep, 0) - 1
                val () = if idx > 1 then Array.update (rep, 2, Array.sub (rep, 1)) else ()
                val () = Array.update (rep, 1, Array.sub (rep, 0))
                val () = Array.update (rep, 0, offset)
              in offset end
          end
        else
          let val offset = offVal - 3
          in
            Array.update (rep, 2, Array.sub (rep, 1));
            Array.update (rep, 1, Array.sub (rep, 0));
            Array.update (rep, 0, offset);
            offset
          end

      fun matchCopy (offset, mlen) =
        let
          val () = if offset < 1 orelse offset > outLen out then raise Zstd else ()
          fun loop k =
            if k >= mlen then ()
            else ( pushByte out (getOut out (outLen out - offset)); loop (k + 1) )
        in loop 0 end

      fun doSeq i =
        if i >= Array.length seqs then ()
        else
          let
            val (ll, ml, offVal) = Array.sub (seqs, i)
            val () = copyLiterals ll
            val offset = computeOffset (offVal, ll)
          in
            matchCopy (offset, ml);
            doSeq (i + 1)
          end
      val () = doSeq 0
      val () = copyLiterals (litTotal - !litPos)
    in () end

  fun decompressBlock (ctx : ctx, strm : istream) =
    let
      val literals = decodeLiterals (ctx, strm)
      val seqs = decodeSequences (ctx, strm)
    in
      executeSequences (ctx, literals, seqs)
    end

  (* ============================== frame ================================== *)
  fun decompress (input : W8V.vector) : W8V.vector =
    let
      val strm = makeIstream input
      val () = if istreamLen strm < 4 then raise Zstd else ()
      val m0 = readByte strm and m1 = readByte strm
      val m2 = readByte strm and m3 = readByte strm
      val () = if not (m0 = 0x28 andalso m1 = 0xB5 andalso m2 = 0x2F andalso m3 = 0xFD)
               then raise Zstd else ()

      val fhd = readByte strm
      val fcsFlag = fhd div 64
      val singleSeg = (fhd div 32) mod 2
      val reserved = (fhd div 8) mod 2
      val checksumFlag = (fhd div 4) mod 2
      val dictFlag = fhd mod 4
      val () = if reserved <> 0 then raise Zstd else ()

      (* window descriptor (ignored; offset validity is checked against the
         current output length during sequence execution) *)
      val () = if singleSeg = 0 then ignore (readByte strm) else ()

      (* dictionary id — unsupported if present and non-zero *)
      val () =
        if dictFlag > 0 then
          let
            val n = case dictFlag of 1 => 1 | 2 => 2 | 3 => 4 | _ => 0
            fun chk i = if i >= n then ()
                        else ( if readByte strm <> 0 then raise Zstd else (); chk (i + 1) )
          in chk 0 end
        else ()

      (* frame content size (consumed but not needed) *)
      val () =
        if singleSeg = 1 orelse fcsFlag > 0 then
          let val n = case fcsFlag of 0 => 1 | 1 => 2 | 2 => 4 | 3 => 8 | _ => 1
          in advanceInput strm n end
        else ()

      val ctx : ctx =
        { out = makeOstream (), huff = ref NONE, ll = ref NONE, ml = ref NONE,
          ofTbl = ref NONE, rep = arr [1, 4, 8] }

      fun blockLoop () =
        let
          val lastBlock = readBits strm 1
          val blockType = readBits strm 2
          val blockLen = readBits strm 21
        in
          ( case blockType of
                0 => let val base = getReadPtr strm blockLen
                     in appendBytes (#out ctx) (input, base, blockLen) end
              | 1 => let val b = Word8.fromInt (readByte strm)
                     in pushRepeat (#out ctx) (b, blockLen) end
              | 2 => let val sub = subIstream strm blockLen
                     in decompressBlock (ctx, sub) end
              | _ => raise Zstd );
          if lastBlock = 1 then () else blockLoop ()
        end
      val () = blockLoop ()
      val () = if checksumFlag = 1 then advanceInput strm 4 else ()
    in
      toVector (#out ctx)
    end

  (* ============================ compressor =============================== *)
  (* Wrap `input` in a valid Zstandard frame using uncompressed Raw_Blocks.
     Single_Segment_flag is set, so Window_Size == Frame_Content_Size. *)
  fun compress (input : W8V.vector) : W8V.vector =
    let
      val n = W8V.length input
      val ob = makeOstream ()
      (* magic *)
      val () = ( pushInt ob 0x28; pushInt ob 0xB5; pushInt ob 0x2F; pushInt ob 0xFD )

      (* frame header: single-segment + frame content size; no checksum/dict *)
      val (fcsFlag, fcsBytes, fcsVal) =
        if n < 256 then (0, 1, n)
        else if n < 65536 + 256 then (1, 2, n - 256)
        else (2, 4, n)
      val fhd = fcsFlag * 64 + 32   (* single_segment_flag = 1 *)
      val () = pushInt ob fhd
      fun emitLE (value, nbytes) =
        let
          fun loop i =
            if i >= nbytes then ()
            else ( pushInt ob (Word.toInt (Word.andb
                     (Word.>> (Word.fromInt value, Word.fromInt (i * 8)), 0wxFF)));
                   loop (i + 1) )
        in loop 0 end
      val () = emitLE (fcsVal, fcsBytes)

      (* emit Raw_Blocks of up to BLOCK_SIZE_MAX bytes *)
      fun emitBlocks pos =
        let
          val remaining = n - pos
          val chunk = Int.min (remaining, BLOCK_SIZE_MAX)
          val isLast = (pos + chunk >= n)
          val header = (if isLast then 1 else 0) + 0 (* type 0 *) + chunk * 8
        in
          pushInt ob (Word.toInt (Word.andb (Word.fromInt header, 0wxFF)));
          pushInt ob (Word.toInt (Word.andb (Word.>> (Word.fromInt header, 0w8), 0wxFF)));
          pushInt ob (Word.toInt (Word.andb (Word.>> (Word.fromInt header, 0w16), 0wxFF)));
          appendBytes ob (input, pos, chunk);
          if isLast then () else emitBlocks (pos + chunk)
        end
      val () = if n = 0 then
                 (* one empty last raw block: header = last(1)|type(0)|size(0) *)
                 ( pushInt ob 1; pushInt ob 0; pushInt ob 0 )
               else emitBlocks 0
    in
      toVector ob
    end
end
