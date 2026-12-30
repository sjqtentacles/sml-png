# sml-png

[![CI](https://github.com/sjqtentacles/sml-png/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-png/actions/workflows/ci.yml)

A [PNG](https://www.w3.org/TR/png/) (Portable Network Graphics) decoder and
encoder in pure Standard ML.

PNG is an 8-byte signature followed by a sequence of length-prefixed,
CRC-32-protected chunks. `IHDR` (always first) gives width/height/bit-depth/
color-type; one or more `IDAT` chunks hold zlib (RFC 1950) compressed,
per-scanline-filtered pixel data; `IEND` terminates the stream. Each
decompressed scanline carries a filter-type byte (0=None, 1=Sub, 2=Up,
3=Average, 4=Paeth) that must be undone to recover raw samples.

No FFI, threads, clock, or randomness: the same input always produces the
same output under **MLton** and **Poly/ML**. `decode` is total — malformed,
truncated, or unsupported input returns `NONE` rather than raising.

## Scope

- **Color types**: truecolor RGB (type 2) and truecolor-with-alpha RGBA
  (type 6) only. Grayscale (0/4) and palette (3) images decode to `NONE`.
- **Bit depth**: 8 bits per channel only.
- **Interlacing**: non-interlaced (Adam7 interlaced images decode to `NONE`).
- **Chunk CRC-32**: verified on every chunk during decode; a mismatch yields
  `NONE`.
- **Compression**: real zlib/DEFLATE via the vendored
  [`sml-deflate`](https://github.com/sjqtentacles/sml-deflate) — LZ77 +
  canonical Huffman (not just stored blocks), so encoded output is
  reasonably compact, not merely valid.
- **Filtering**: decode implements and un-applies all five PNG filter types
  (None/Sub/Up/Average/Paeth); encode always emits filter type 0 (None) for
  every scanline — simple and correct, if not optimal for compression ratio.
- Ancillary chunks (`gAMA`, `tEXt`, …) and `PLTE` are skipped on decode
  rather than interpreted. Unknown critical chunks, image data split by another
  chunk and a misplaced or malformed `IHDR` yield `NONE`. As in libpng, data in
  `IEND` and `IDAT` chunks after the first consecutive run are ignored.
- **Size**: the inflated image data must be at least as long as the dimensions
  call for (surplus bytes are ignored), and the dimensions may call for at most
  2^31 - 1 bytes. Inflating stops at the length the dimensions call for;
  surplus data, and then the zlib checksum, is not checked.

This covers the two most common real-world PNG shapes (opaque and
alpha-blended truecolor). Broader coverage (16-bit depth, grayscale,
palette, interlacing) is future work.

## API

```sml
signature PNG =
sig
  type image =
    { width    : int
    , height   : int
    , hasAlpha : bool
    , pixels   : Word8Vector.vector
      (* row-major, top-to-bottom; 3 bytes/pixel (RGB) if not hasAlpha,
         else 4 bytes/pixel (RGBA) *)
    }

  exception Invalid of string                      (* raised by encode *)
  val decode : Word8Vector.vector -> image option  (* NONE on malformed/unsupported input *)
  val encode : image -> Word8Vector.vector
end
```

## Example

Running [`examples/demo.sml`](examples/demo.sml) with `make example` builds a
64x64 RGBA test pattern (concentric rings over a diagonal gradient), encodes
it to PNG, decodes it straight back to confirm a lossless round trip, and
writes the bytes to [`assets/demo.png`](assets/demo.png):

```
round-trip lossless: true
wrote assets/demo.png (13357 bytes, 64x64, RGBA)
raw RGBA: 16384 bytes -> PNG 13357 bytes (81.5% of raw)
```

`assets/demo.png` is a real, standards-conformant PNG — verified with the
system `file` command and decoded independently with CPython's `zlib`
module — and is checked into the repo. Output is byte-identical under MLton
and Poly/ML.

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both, plus the byte-identical gate
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-png
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-png/png.mlb` from your own `.mlb`
(MLton / MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                   smlpkg manifest (requires sml-deflate)
Makefile                                  MLton + Poly/ML targets
.github/workflows/ci.yml                  CI: MLton + Poly/ML
lib/github.com/sjqtentacles/
  sml-png/
    png.sig      PNG signature
    png.sml      chunk framing, filters, zlib wiring
    sources.mlb  ordered source list (pulls in vendored sml-deflate)
    png.mlb      public basis
  sml-deflate/   vendored dependency (committed) -- RFC 1950 zlib inflate/deflate
  sml-codec/     vendored transitive dependency (committed) -- CRC-32
examples/
  demo.sml       builds, encodes, round-trips, and writes assets/demo.png
assets/
  demo.png       committed output of `make example` (byte-identical both compilers)
test/
  harness.sml    shared assertion harness
  test.sml       known-good/malformed decode vectors + round-trip suite (92 checks)
  entry.sml / main.sml
tools/polybuild   Poly/ML build wrapper
```

## Tests

92 deterministic checks: decoding a hand-constructed known-good 1x1 red PNG
built with CPython's reference `zlib` (independent of this codec's own
deflate/inflate); rejection of malformed/unsupported input (truncated,
bad signature, corrupted chunk CRC-32, palette color type, 16-bit depth,
Adam7 interlacing, missing `IEND`, bad chunk structure, wrong image data
length); `Invalid` from `encode` on bad dimensions or pixel counts; and encode-then-decode round trips
across RGB and RGBA images of varying shapes (square, tall, wide, 1x1,
solid-color) verifying every pixel matches exactly. `make all-tests` checks
identical stdout under both compilers.

## License

MIT. See [LICENSE](LICENSE).
