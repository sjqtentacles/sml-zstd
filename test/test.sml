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

      (* passes only when `Zstd` itself is raised *)
      fun rejects name input =
        check name ((ignore (Zstd.decompress input); false)
                    handle Zstd.Zstd => true | _ => false)
      val magic = bytes [0x28,0xB5,0x2F,0xFD]
      fun frame xs = concatV [magic, bytes xs]

      val () = section "Huffman weight streams of the wrong length"
      val () = rejects "weight table whose states consume no bits"
                 (frame [0x20,0x00,0x45,0x00,0x00,0x12,0x40,0x01,0x04,
                         0xF0,0x03,0xFF,0xFF])
      val () = rejects "weight stream yielding too many weights"
                 (Word8Vector.mapi (fn (i, b) => if i = 12 then 0wx39 else b)
                    Fixtures.loremL1Zst)

      (* ===== several frames in one input ===== *)
      val () = section "concatenated and skippable frames"
      fun skippable (n, content) =
        concatV [bytes [0x50 + n, 0x2A, 0x4D, 0x18, length content, 0, 0, 0],
                 bytes content]
      fun decodes name (s, input) =
        checkBytes name (strBytes s, Zstd.decompress input handle _ => bytes [0,0,0])
      val () = decodes "two frames" ("Hi!Hi!", concatV [rawFrame, rawFrame])
      val () = decodes "frame with a checksum, then another"
                 (Fixtures.helloText ^ "Hi!", concatV [Fixtures.helloZst, rawFrame])
      val () = decodes "skippable frame before"
                 ("Hi!", concatV [skippable (0, [0xDE,0xAD,0xBE,0xEF]), rawFrame])
      val () = decodes "skippable frames between and after"
                 ("Hi!Hi!", concatV [rawFrame, skippable (15, []), rawFrame,
                                     skippable (7, [0x28])])
      val () = decodes "only a skippable frame" ("", skippable (3, [1,2,3]))
      val () = rejects "trailing bytes" (concatV [rawFrame, strBytes "JUNK"])
      val () = rejects "one trailing byte" (concatV [rawFrame, bytes [0]])
      val () = rejects "second frame truncated" (concatV [rawFrame, magic])
      val () = rejects "skippable frame longer than the input"
                 (bytes [0x50,0x2A,0x4D,0x18,5,0,0,0,1,2,3,4])
      val () = rejects "skippable frame of 2^32 - 1 bytes"
                 (bytes [0x50,0x2A,0x4D,0x18,0xFF,0xFF,0xFF,0xFF,1])
      val () = rejects "magic just past the skippable range"
                 (concatV [bytes [0x60,0x2A,0x4D,0x18,0,0,0,0], rawFrame])
      (* Compressed block: no literals, one sequence with offset value 4
         (distance 1) and match length 3. After "Hi!" in the same frame it
         repeats the last byte; at the start of a frame it reaches back too far. *)
      val matchBlock = [0x00,0x01,0x54,0x00,0x02,0x00,0x04]
      val () = decodes "match within the frame"
                 ("Hi!!!!", frame ([0x00,0x38, 0x18,0,0, 0x48,0x69,0x21, 0x3D,0,0]
                                   @ matchBlock))
      val () = rejects "match reaching into the previous frame"
                 (concatV [rawFrame, frame ([0x00,0x38, 0x3D,0,0] @ matchBlock)])

      (* ===== sizes declared by the frame header ===== *)
      val () = section "content size and maximum block size"
      val hi = [0x48,0x69,0x21]
      val () = rejects "content size 5, 3 bytes" (frame ([0x20,5,0x19,0,0] @ hi))
      val () = rejects "content size 2, 3 bytes" (frame ([0x20,2,0x19,0,0] @ hi))
      val () = rejects "content size 0, 2097151-byte RLE block"
                 (frame [0x20,0,0xFB,0xFF,0xFF,0])
      val () = checkBytes "2-byte content size is offset by 256"
                 (repeatByte (258, 9), Zstd.decompress (frame [0x60,2,0, 0x13,0x08,0, 9]))
      val () = rejects "2-byte content size one short"
                 (frame [0x60,3,0, 0x13,0x08,0, 9])
      val () = decodes "4-byte content size" ("Hi!", frame ([0xA0,3,0,0,0,0x19,0,0] @ hi))
      val () = decodes "8-byte content size"
                 ("Hi!", frame ([0xE0,3,0,0,0,0,0,0,0,0x19,0,0] @ hi))
      val () = rejects "8-byte content size of 2^63 + 3"
                 (frame ([0xE0,3,0,0,0,0,0,0,0x80,0x19,0,0] @ hi))
      val () = decodes "content size beside a window descriptor"
                 ("Hi!", frame ([0x80,0x00,3,0,0,0,0x19,0,0] @ hi))
      (* window descriptor 0x00 is 1 KiB, 0x01 adds an eighth, 0x38 is 128 KiB *)
      fun rle (window, n) =
        frame [0x00, window, (n mod 32) * 8 + 3, (n div 32) mod 256, n div 8192, 7]
      fun fits name (window, n) =
        checkBytes name (repeatByte (n, 7), Zstd.decompress (rle (window, n)))
      val () = fits "block as large as a 1 KiB window" (0x00, 1024)
      val () = rejects "block larger than a 1 KiB window" (rle (0x00, 1025))
      val () = fits "block as large as a 1152-byte window" (0x01, 1152)
      val () = rejects "block larger than a 1152-byte window" (rle (0x01, 1153))
      val () = fits "128 KiB block" (0xFF, 131072)
      val () = rejects "block over 128 KiB" (rle (0xFF, 131073))
      (* as matchBlock, with a match of 65539 bytes *)
      fun longMatch window =
        frame ([0x00,window, 0x18,0,0] @ hi
               @ [0x4D,0,0, 0x00,0x01,0x54,0x00,0x02,0x34,0,0,0x04])
      val () = checkBytes "long match inside a 128 KiB window"
                 (concatV [strBytes "Hi", repeatByte (65540, 0x21)],
                  Zstd.decompress (longMatch 0x38))
      val () = rejects "compressed block regenerating more than its window"
                 (longMatch 0x00)

      (* ===== frame header written by compress ===== *)
      val () = section "compress frame header"
      fun header (n, k) =
        vecToInts (Word8VectorSlice.vector (Word8VectorSlice.slice
          (Zstd.compress (Word8Vector.tabulate (n, fn _ => 0w0)), 4, SOME k)))
      val () = checkIntList "128 KiB: single segment"
                 ([0xA0, 0,0,2,0], header (131072, 5))
      val () = checkIntList "over 128 KiB: 128 KiB window"
                 ([0x80, 0x38, 1,0,2,0], header (131073, 6))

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

      val () = roundTrip "131072 bytes" (Word8Vector.tabulate (131072, Word8.fromInt))
      val () = roundTrip "131073 bytes" (Word8Vector.tabulate (131073, Word8.fromInt))

      (* a deterministic mixed corpus *)
      val () = roundTrip "repeated 4-byte token x300"
                 (bytes (List.tabulate (1200, fn i =>
                    List.nth ([0xDE,0xAD,0xBE,0xEF], i mod 4))))
    in () end

  fun run () = (reset (); runAll (); Harness.run ())
end
