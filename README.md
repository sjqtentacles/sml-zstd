# sml-zstd

[![CI](https://github.com/sjqtentacles/sml-zstd/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-zstd/actions/workflows/ci.yml)

Pure [Standard ML](https://en.wikipedia.org/wiki/Standard_ML) implementation of
the **Zstandard** ([RFC 8878](https://www.rfc-editor.org/rfc/rfc8878)) frame
format — full decompression plus a simple raw-block compressor — with **zero
dependencies**. Builds and tests cleanly under both
[MLton](http://mlton.org/) and [Poly/ML](https://www.polyml.org/).

## Overview

[Zstandard](https://github.com/facebook/zstd) is a fast LZ77-family codec with
entropy coding (Huffman for literals, Finite State Entropy for sequences). This
library reads genuine reference frames produced by the `zstd` CLI and
reconstructs the original bytes.

- **Decompressor** — parses the Zstandard frame (magic number, frame header
  descriptor, window descriptor, frame content size, dictionary-id rules,
  optional content checksum) and the block stream. For each block it handles the
  three block types and, inside compressed blocks, the literals section
  (Huffman, including the 4-stream and treeless variants) and the FSE-coded
  sequences section, then runs LZ-style sequence execution (with the three
  repeat offsets) to rebuild the output.
- **Compressor** — emits **Raw blocks** (block type 0) wrapped in a valid
  frame carrying the frame content size (single-segment up to 128 KiB of input,
  a 128 KiB window beyond that). The output is a fully
  valid Zstandard stream that the reference `zstd` CLI decodes correctly; it
  does no entropy coding, so it does not shrink data (size ≈ input + framing
  overhead). Its job is to produce spec-correct frames, not small ones.

Everything operates on `Word8Vector.vector`. The implementation is split for
readability into `bitio.sml` (forward LSB-first + reverse MSB-first bit
readers and a growable output buffer), `fse.sml` (FSE table build + decode),
`huff.sml` (Huffman table description + 1-/4-stream decode), and `zstd.sml`
(frame/block/literals/sequences orchestration and the compressor).

## Why

A small, readable, dependency-free Zstandard decoder is handy for embedding into
SML programs, for teaching how Huffman + FSE entropy coding and LZ sequence
execution fit together, and as a cross-checked reference for the frame layout.
The decompressor is written to the spec and validated against the reference
encoder; the compressor is validated by round-tripping and by feeding its output
back through the real `zstd` CLI.

## Install

Using [smlpkg](https://github.com/diku-dk/smlpkg):

```sh
smlpkg add github.com/sjqtentacles/sml-zstd
smlpkg sync
```

Then add the library to your MLB file:

```
$(SML_LIB)/basis/basis.mlb
lib/github.com/sjqtentacles/sml-zstd/sources.mlb
```

## Usage

```sml
(* Decompress a real .zst frame *)
val restored = Zstd.decompress frameBytes

(* Round-trip a byte vector through our raw-block compressor *)
val original   = Byte.stringToBytes "hello hello hello world"
val compressed = Zstd.compress original
val restored2  = Zstd.decompress compressed

val () =
  if restored2 = original
  then print "round-trip OK\n"
  else print "mismatch!\n"
```

The signature exposes:

```sml
signature ZSTD =
sig
  exception Zstd                                  (* malformed / unsupported input *)
  val compress   : Word8Vector.vector -> Word8Vector.vector
  val decompress : Word8Vector.vector -> Word8Vector.vector
end
```

`decompress` concatenates the contents of all frames in the input and passes
over skippable frames. It raises `Zstd` on a bad magic number, bytes after the
last frame, a truncated frame or block, reserved/invalid field values, a block
or frame whose size disagrees with its header, or a frame that requires a
dictionary.

## What's implemented

**Decode (priority):**

| Area | Status |
| --- | --- |
| Frame header (FHD, window descriptor, all 4 frame-content-size widths, dictionary-id rules) | implemented + tested |
| Concatenated and skippable frames | implemented + tested |
| Content checksum (parsed and skipped) | implemented + tested (the `-19` reference frames carry one) |
| Block framing: Raw / RLE / Compressed | implemented + tested |
| Literals: Raw, Huffman 1-stream, Huffman 4-stream, Treeless | implemented + tested |
| Literals: RLE | implemented (not covered by a dedicated reference fixture) |
| Huffman weights: direct + FSE-compressed | implemented + tested |
| Sequences: Predefined, FSE-compressed, Repeat modes | implemented + tested |
| Sequences: RLE mode | implemented (not covered by a dedicated reference fixture) |
| LZ sequence execution + 3 repeat offsets, multi-block frames | implemented + tested |
| Dictionaries | **not supported** — dictionary frames raise `Zstd` |

**Compress:** raw blocks only (≤128 KiB each) wrapped in a valid frame with the
frame content size; no Huffman/FSE, no checksum. Verified to decode with the
reference `zstd` CLI.

The reference fixtures are produced by the real `zstd` CLI (see
`tools/gen_fixtures.py`); re-generate with `make fixtures`. A single 150 KiB varied
corpus frame is included specifically to exercise treeless literals, 1- and
4-stream Huffman, FSE-compressed sequence tables, and repeat-offset modes in one
multi-block frame.

## Example

```sh
make example
```

```
== decode a real reference zstd frame ==
  zstd -19 of 'hello hello hello world' -> 30 bytes
  decompressed: "hello hello hello world"

== compress -> decompress round-trips ==
text:
  original   : "the quick brown fox jumps over the lazy dog" (43 bytes)
  compressed : 52 bytes
  round-trip : OK
repetitive:
  original   : <128 bytes> (128 bytes)
  compressed : 137 bytes
  round-trip : OK
empty:
  original   : "" (0 bytes)
  compressed : 9 bytes
  round-trip : OK
```

## Testing

The suite (strict TDD: signature + reference vectors written before the
implementation) covers hand-constructed Raw- and RLE-block frames decoded to
known bytes; real `zstd` CLI reference frames spanning raw literals, 1-/4-stream
Huffman, treeless literals, FSE-compressed and repeat-mode sequences, and
multi-block frames; malformed-input errors; and `decompress (compress v) = v`
round-trips over empty, single-byte, repetitive, text, alternating,
pseudo-random, and multi-block (>128 KiB) inputs.

```sh
make test        # MLton
make test-poly   # Poly/ML
```

Both compilers report `63 passed, 0 failed`, with byte-identical output.

## License

MIT.
