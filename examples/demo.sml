(* demo.sml -- deterministic showcase for sml-zstd.
   Run with `make example`. The exact stdout is pasted into README.md. *)

fun pr s = print s
fun prln s = print (s ^ "\n")

(* a real Zstandard frame produced by the reference `zstd` CLI:
     printf 'hello hello hello world' | zstd -19
   decoding it proves we read genuine reference frames, not just our own. *)
val helloFrame : Word8Vector.vector =
  Word8Vector.fromList (List.map Word8.fromInt
    [0x28,0xB5,0x2F,0xFD,0x04,0x68,0x8D,0x00,0x00,0x58,0x68,0x65,0x6C,0x6C,
     0x6F,0x20,0x77,0x6F,0x72,0x6C,0x64,0x01,0x00,0xE1,0x4A,0x11,0x29,0x57,
     0x97,0x6A])

fun showOrig v =
  let val n = Word8Vector.length v
  in if n <= 48 then "\"" ^ Byte.bytesToString v ^ "\""
     else "<" ^ Int.toString n ^ " bytes>"
  end

fun roundTrip label original =
  let
    val compressed = Zstd.compress original
    val restored   = Zstd.decompress compressed
    val ok         = restored = original
  in
    prln (label ^ ":");
    prln ("  original   : " ^ showOrig original
          ^ " (" ^ Int.toString (Word8Vector.length original) ^ " bytes)");
    prln ("  compressed : " ^ Int.toString (Word8Vector.length compressed) ^ " bytes");
    prln ("  round-trip : " ^ (if ok then "OK" else "MISMATCH"))
  end

val () =
  let
    val decoded = Zstd.decompress helloFrame
  in
    prln "== decode a real reference zstd frame ==";
    prln ("  zstd -19 of 'hello hello hello world' -> "
          ^ Int.toString (Word8Vector.length helloFrame) ^ " bytes");
    prln ("  decompressed: \"" ^ Byte.bytesToString decoded ^ "\"");
    prln "";
    prln "== compress -> decompress round-trips ==";
    roundTrip "text" (Byte.stringToBytes "the quick brown fox jumps over the lazy dog");
    roundTrip "repetitive" (Byte.stringToBytes (concat (List.tabulate (64, fn _ => "ab"))));
    roundTrip "empty" (Byte.stringToBytes "")
  end
