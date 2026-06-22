(* bitio.sml — low-level IO for the Zstandard decoder.

   This is a faithful port of the IO/bitstream primitives in zstd's official
   "educational decoder" (doc/educational_decoder/zstd_decompress.c):

   - a forward, byte+bit, little-endian input stream ([istream]) used for
     byte-aligned frame/block/section headers and the (forward, LSB-first)
     FSE table-description bitstream;
   - the reverse bitstream reader ([streamReadBits]) used for FSE / Huffman
     entropy streams, which are read from the end towards the beginning;
   - a growable output buffer ([ostream]) that doubles as the back-reference
     window for sequence execution.

   All bit reads are little-endian (bit `offset` is the LSB of the result),
   matching the reference `read_bits_LE`. MLton's default int is 32-bit, so
   single reads are limited to <= 30 bits (callers handle wider byte-aligned
   fields explicitly). *)

(* Shared error for the whole library. The public `Zstd` exception aliases
   this. *)
structure ZErr = struct exception Zstd end

structure BitIo =
struct
  structure W8V = Word8Vector

  fun raiseZ () = raise ZErr.Zstd

  fun byteAt (data, i) = Word8.toInt (W8V.sub (data, i))

  (* 2^n for 0 <= n <= 30 (stays within signed 32-bit int). *)
  fun pow2 n = Word.toInt (Word.<< (0w1, Word.fromInt n))

  (* index of highest set bit, ~1 if num = 0 (cf. highest_set_bit) *)
  fun highestSetBit (num : int) =
    let
      fun loop i = if i < 0 then ~1
                   else if pow2 i <= num then i
                   else loop (i - 1)
    in loop 30 end

  (* mask to the low n bits using Word arithmetic *)
  fun lowMask (v, n) =
    Word.toInt (Word.andb (Word.fromInt v, Word.fromInt (pow2 n - 1)))

  (* ---- read_bits_LE: read `numBits` (<=30) from `data`, starting at the
     bit position `base*8 + offset`, little-endian (offset bit = LSB). ---- *)
  fun readBitsLE (data, base, numBits, offset) =
    let
      fun loop (pos, bitOff, left, shift, acc) =
        if left <= 0 then acc
        else
          let
            val mask = if left >= 8 then 0xff else pow2 left - 1
            val b = byteAt (data, pos)
            val v = Word.toInt (Word.andb
                      (Word.>> (Word.fromInt b, Word.fromInt bitOff),
                       Word.fromInt mask))
            val acc = acc + v * pow2 shift
          in
            loop (pos + 1, 0, left - (8 - bitOff), shift + (8 - bitOff), acc)
          end
    in
      loop (base + offset div 8, offset mod 8, numBits, 0, 0)
    end

  (* ---- reverse (end-to-start) bitstream read over the sub-vector starting
     at byte `base`. `offset` is an absolute bit position; it is decremented
     by `bits` and then `bits` bits are read little-endian. If `offset` goes
     negative the missing low bits are filled with 0 (cf. STREAM_read_bits). *)
  fun streamReadBits (data, base, bits, offset) =
    let
      val () = offset := !offset - bits
      val off = !offset
      val (actualBits, actualOff) =
        if off < 0 then (bits + off, 0) else (bits, off)
      val res =
        if actualBits <= 0 then 0
        else readBitsLE (data, base, actualBits, actualOff)
    in
      if off < 0 then (if ~off >= 30 then 0 else res * pow2 (~off))
      else res
    end

  (* Compute the initial reverse-stream bit offset for the sub-vector
     [base, base+len): skip the padding (the final 1-bit + trailing zeros)
     in the last byte. A zero last byte is invalid. *)
  fun reverseInit (data, base, len) =
    if len = 0 then raiseZ ()
    else
      let
        val last = byteAt (data, base + len - 1)
        val () = if last = 0 then raiseZ () else ()
        val padding = 8 - highestSetBit last
      in
        len * 8 - padding
      end

  (* ============================ forward istream ============================ *)
  type istream = { data : W8V.vector, pos : int ref, stop : int ref, bit : int ref }

  fun makeIstream (data : W8V.vector) : istream =
    { data = data, pos = ref 0, stop = ref (W8V.length data), bit = ref 0 }

  (* an istream over [absStart, absStop) of the same underlying vector *)
  fun istreamRange (data, absStart, absStop) : istream =
    { data = data, pos = ref absStart, stop = ref absStop, bit = ref 0 }

  fun istreamLen ({ pos, stop, bit, ... } : istream) =
    if !bit <> 0 then raiseZ () else !stop - !pos

  (* read `n` (>=1, <=24) bits little-endian and advance *)
  fun readBits ({ data, pos, stop, bit } : istream) n =
    let
      val b = !bit
      val p = !pos
      val bytesNeeded = (n + b + 7) div 8
      val fullBytes = (n + b) div 8
      val () = if p + bytesNeeded > !stop then raiseZ () else ()
      val res = readBitsLE (data, p, n, b)
    in
      bit := (n + b) mod 8;
      pos := p + fullBytes;
      res
    end

  (* move the read cursor back by `n` bits (cf. IO_rewind_bits) *)
  fun rewindBits ({ pos, bit, ... } : istream) n =
    let
      val newOffset = !bit - n
      val bytes = (~(newOffset - 7)) div 8
    in
      pos := !pos - bytes;
      bit := ((newOffset mod 8) + 8) mod 8
    end

  (* advance to the next byte boundary if mid-byte (cf. IO_align_stream) *)
  fun alignStream ({ pos, stop, bit, ... } : istream) =
    if !bit <> 0 then
      ( if !pos >= !stop then raiseZ () else ();
        pos := !pos + 1; bit := 0 )
    else ()

  (* read a single byte; the stream must be byte aligned *)
  fun readByte ({ data, pos, stop, bit } : istream) =
    if !bit <> 0 then raiseZ ()
    else if !pos >= !stop then raiseZ ()
    else let val b = byteAt (data, !pos) in pos := !pos + 1; b end

  (* advance `len` bytes and return the absolute start of that chunk; the
     stream must be byte aligned (cf. IO_get_read_ptr) *)
  fun getReadPtr ({ data, pos, stop, bit } : istream) len =
    if !bit <> 0 then raiseZ ()
    else if len < 0 orelse !pos + len > !stop then raiseZ ()
    else let val base = !pos in pos := base + len; base end

  (* a sub-stream consuming `len` bytes (cf. IO_make_sub_istream) *)
  fun subIstream (in0 : istream) len =
    let val base = getReadPtr in0 len
    in istreamRange (#data in0, base, base + len) end

  fun advanceInput (in0 : istream) len = ignore (getReadPtr in0 len)

  (* read an unsigned little-endian field of `nbytes` (byte aligned). For
     values that may exceed the 32-bit int range, callers use the saturating
     variants below. *)
  fun readBytesInt (in0 as { data, ... } : istream) nbytes =
    let
      val base = getReadPtr in0 nbytes
      fun loop (i, acc) =
        if i >= nbytes then acc
        else loop (i + 1, acc + byteAt (data, base + i) * pow2 (i * 8))
    in
      loop (0, 0)
    end

  (* ============================= ostream =================================== *)
  type ostream = { arr : Word8.word array ref, len : int ref }

  fun makeOstream () : ostream = { arr = ref (Array.array (1024, 0w0)), len = ref 0 }

  fun ensureCap ({ arr, len } : ostream) extra =
    let
      val cap = Array.length (!arr)
      val need = !len + extra
    in
      if need <= cap then ()
      else
        let
          fun grow c = if c >= need then c else grow (c * 2)
          val a' = Array.array (grow (cap * 2), 0w0)
        in
          Array.copy { src = !arr, dst = a', di = 0 };
          arr := a'
        end
    end

  fun pushByte (ob as { arr, len } : ostream) (b : Word8.word) =
    ( ensureCap ob 1; Array.update (!arr, !len, b); len := !len + 1 )

  fun pushInt ob b = pushByte ob (Word8.fromInt b)

  fun outLen ({ len, ... } : ostream) = !len

  fun getOut ({ arr, ... } : ostream) i = Array.sub (!arr, i)

  (* append `n` bytes from the underlying vector starting at absolute `base` *)
  fun appendBytes (ob as { arr, len } : ostream) (data, base, n) =
    ( ensureCap ob n;
      let
        fun loop i =
          if i >= n then ()
          else ( Array.update (!arr, !len + i, W8V.sub (data, base + i)); loop (i + 1) )
      in loop 0 end;
      len := !len + n )

  (* RLE fill *)
  fun pushRepeat (ob as { arr, len } : ostream) (b : Word8.word, n) =
    ( ensureCap ob n;
      let fun loop i = if i >= n then () else (Array.update (!arr, !len + i, b); loop (i + 1))
      in loop 0 end;
      len := !len + n )

  fun toVector ({ arr, len } : ostream) =
    W8V.tabulate (!len, fn i => Array.sub (!arr, i))
end
