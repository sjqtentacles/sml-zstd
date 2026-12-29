(* zstd.sig — Zstandard (RFC 8878) frame de/compression *)
signature ZSTD =
sig
  (* Raised on malformed / truncated / unsupported Zstandard input during
     decompression. *)
  exception Zstd

  (* Compress a byte vector into a valid Zstandard frame.

     This is a correct-but-simple compressor: it wraps the input in a valid
     frame using uncompressed `Raw_Block`s (block type 0).  The output is a
     fully valid Zstandard stream — `decompress` round-trips it exactly, and
     the reference `zstd` CLI also decodes it — but it performs no entropy
     coding, so it does not reduce size. *)
  val compress   : Word8Vector.vector -> Word8Vector.vector

  (* Decompress Zstandard data back into the original bytes. The input is one
     or more frames, whose contents are concatenated; skippable frames are
     passed over. Every byte must belong to a frame, and a frame's content must
     match the size its header declares.

     Implements the frame format, block framing (Raw / RLE / Compressed),
     the literals section (Raw / RLE / Huffman / Treeless), the FSE-coded
     sequences section, and LZ-style sequence execution with repeat offsets.
     Raises [Zstd] on malformed, truncated, or unsupported input (e.g. a
     dictionary-dependent frame, or a checksum-only field that cannot be
     interpreted). *)
  val decompress : Word8Vector.vector -> Word8Vector.vector
end
