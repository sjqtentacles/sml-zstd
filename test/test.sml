structure Tests =
struct
  open Harness

  (* ---- byte-vector helpers ---- *)
  fun bytes (xs : int list) : Word8Vector.vector =
    Word8Vector.fromList (List.map Word8.fromInt xs)

  fun vecToInts (v : Word8Vector.vector) : int list =
    Word8Vector.foldr (fn (b, acc) => Word8.toInt b :: acc) [] v

  fun strBytes (s : string) : Word8Vector.vector = Byte.stringToBytes s

  fun concatV (vs : Word8Vector.vector list) : Word8Vector.vector =
    Word8Vector.concat vs

  (* readable byte-vector equality check (truncates long dumps) *)
  fun checkBytes name (expected, actual) =
    if expected = actual then
      check name true
    else
      let
        val el = Word8Vector.length expected
        val al = Word8Vector.length actual
        fun show v =
          let
            val n = Word8Vector.length v
            val k = Int.min (n, 24)
            val head = List.tabulate (k, fn i => Word8.toInt (Word8Vector.sub (v, i)))
          in
            "len=" ^ Int.toString n ^ " ["
            ^ String.concatWith "," (List.map Int.toString head)
            ^ (if n > k then ",..." else "") ^ "]"
          end
      in
        ( print ("    expected " ^ show expected ^ "\n    but got  " ^ show actual ^ "\n");
          check name false )
      end

  fun repeatByte (n, b) = bytes (List.tabulate (n, fn _ => b))

  (* ---------------------------------------------------------------- *)
  fun runAll () =
    let
      (* ===== decode: hand-constructed frames (validated with real zstd) ===== *)
      val () = section "decode (hand-constructed frames)"

      (* Raw_Block frame: magic, FHD=0x20 (single-segment, 1-byte FCS), FCS=3,
         block header {last=1,type=0,size=3} = 0x19,0x00,0x00, content "Hi!" *)
      val rawFrame = bytes [0x28,0xB5,0x2F,0xFD,0x20,0x03,0x19,0x00,0x00,0x48,0x69,0x21]
      val () = checkBytes "raw-block frame -> Hi!"
                 (strBytes "Hi!", Zstd.decompress rawFrame)

      (* RLE_Block frame: FCS=10, block header {last=1,type=1,size=10}
         = 0x53,0x00,0x00, single byte 0x7A repeated 10x *)
      val rleFrame = bytes [0x28,0xB5,0x2F,0xFD,0x20,0x0A,0x53,0x00,0x00,0x7A]
      val () = checkBytes "rle-block frame -> 10 z's"
                 (repeatByte (10, 0x7A), Zstd.decompress rleFrame)

      (* ===== decode: real reference frames from the zstd CLI ===== *)
      val () = section "decode (real zstd CLI frames)"

      val () = checkBytes "empty.zst -> empty"
                 (bytes [], Zstd.decompress Fixtures.emptyZst)
      val () = checkBytes "one byte 'Q'"
                 (strBytes Fixtures.oneText, Zstd.decompress Fixtures.oneZst)
      val () = checkBytes "hello (level 19)"
                 (strBytes Fixtures.helloText, Zstd.decompress Fixtures.helloZst)
      val () = checkBytes "lorem ipsum (level 19, Huffman+FSE)"
                 (strBytes Fixtures.loremText, Zstd.decompress Fixtures.loremZst)
      val () = checkBytes "lorem ipsum (level 1)"
                 (strBytes Fixtures.loremText, Zstd.decompress Fixtures.loremL1Zst)

      val bigExpected =
        concatV (List.tabulate (Fixtures.bigReps,
                   fn _ => strBytes (Fixtures.loremText ^ "\n")))
      val () = checkBytes "big repeated lorem (4-stream Huffman)"
                 (bigExpected, Zstd.decompress Fixtures.bigZst)

      val () = checkBytes "4096 a's (RLE / repetitive)"
                 (repeatByte (Fixtures.aRunLen, 0x61), Zstd.decompress Fixtures.aRunZst)

      val abcExpected =
        concatV (List.tabulate (Fixtures.abcReps, fn _ => Fixtures.abcUnit))
      val () = checkBytes "abc x400 (sequences w/ repeat offsets)"
                 (abcExpected, Zstd.decompress Fixtures.abcZst)

      val () = checkBytes "incompressible random (raw block/literals)"
                 (Fixtures.randomOrig, Zstd.decompress Fixtures.randomZst)

      (* 150 KiB varied corpus: multi-block frame exercising 4-stream and
         1-stream Huffman, Treeless literals, FSE-compressed sequence tables,
         and Repeat-mode sequence tables (all verified present, see README). *)
      val () = checkBytes "mixed 150KiB (treeless + FSE seq + repeat modes)"
                 (strBytes Fixtures.mixText, Zstd.decompress Fixtures.mixZst)

      (* ===== decode: malformed input raises Zstd ===== *)
      val () = section "decode errors"
      val () = checkRaises "bad magic raises"
                 (fn () => Zstd.decompress (bytes [0x00,0x01,0x02,0x03,0x04]))
      val () = checkRaises "truncated frame raises"
                 (fn () => Zstd.decompress (bytes [0x28,0xB5,0x2F,0xFD]))
      val () = checkRaises "truncated raw block raises"
                 (fn () => Zstd.decompress
                    (bytes [0x28,0xB5,0x2F,0xFD,0x20,0x05,0x29,0x00,0x00,0x41]))

      (* ===== compress -> own decode (round trip) ===== *)
      val () = section "round-trip (compress then decompress)"
      fun roundTrip name v = checkBytes name (v, Zstd.decompress (Zstd.compress v))

      val () = roundTrip "empty" (bytes [])
      val () = roundTrip "single byte" (bytes [0x42])
      val () = roundTrip "two bytes" (bytes [0x01, 0x02])
      val () = roundTrip "hello world" (strBytes "hello world")
      val () = roundTrip "256 a's" (repeatByte (256, 0x61))
      val () = roundTrip "5000 same byte" (repeatByte (5000, 0x7A))
      val () = roundTrip "text with repeats"
                 (strBytes "abcabcabcabcabcabcabcabcabcabc")
      val () = roundTrip "lorem ipsum" (strBytes Fixtures.loremText)
      val () = roundTrip "alternating ababab (2000)"
                 (bytes (List.tabulate (2000, fn i => if i mod 2 = 0 then 0x61 else 0x62)))

      (* pseudo-random / incompressible bytes (deterministic LCG, sml-lz4 style) *)
      val rnd =
        let
          val st = ref 0w12345
          fun next () =
            ( st := !st * 0w1103515245 + 0w12345;
              Word.toInt (Word.andb (Word.>> (!st, 0w16), 0wxFF)) )
        in
          bytes (List.tabulate (1000, fn _ => next ()))
        end
      val () = roundTrip "pseudo-random 1000 bytes" rnd

      (* large input spanning multiple raw blocks (>128 KiB) *)
      val large =
        bytes (List.tabulate (200000, fn i =>
          (i * 31 + (i div 7)) mod 256))
      val () = roundTrip "200000 bytes (multi-block)" large

      (* a deterministic mixed corpus *)
      val () = roundTrip "repeated 4-byte token x300"
                 (bytes (List.tabulate (1200, fn i =>
                    List.nth ([0xDE,0xAD,0xBE,0xEF], i mod 4))))
    in () end

  fun run () = (reset (); runAll (); Harness.run ())
end
