(* png.sig

   Pure-Standard-ML PNG (Portable Network Graphics) codec.

   PNG (https://www.w3.org/TR/png/) is an 8-byte signature followed by a
   sequence of length-prefixed, CRC-32-protected chunks:

     [4-byte length][4-byte type, e.g. "IHDR"][length bytes of data][4-byte CRC-32]

   `IHDR` (always first) gives width/height/bit-depth/color-type/etc; one or
   more `IDAT` chunks (concatenated) hold zlib (RFC 1950) compressed,
   per-scanline-filtered pixel data; `IEND` (empty, always last) terminates
   the stream. Each decompressed scanline is prefixed with a filter-type byte
   (0=None, 1=Sub, 2=Up, 3=Average, 4=Paeth) that must be undone to recover
   raw samples.

   Scope (see README for full detail): 8-bit-depth, non-interlaced images of
   color type 2 (truecolor RGB) and color type 6 (truecolor+alpha RGBA) only
   — the two most common real-world cases. Other bit depths, color types
   (grayscale, palette), and Adam7 interlacing are unsupported and decode to
   `NONE`. `decode` is total: any malformed, truncated, or unsupported input
   yields `NONE` rather than raising. Malformed includes an unknown critical
   chunk, image data split by a chunk other than `IDAT`, and image data that
   is shorter than the dimensions call for. As in libpng, image data past the
   last scanline, `IDAT` chunks after the first consecutive run, data in
   `IEND` and bytes after `IEND` are ignored.

   Images whose filtered data (height * (1 + bytes per row)) is over 2^31 - 1
   bytes are unsupported in both directions. `decode` stops
   inflating once it has the filtered data that the dimensions call for, so
   its memory use is bounded by the dimensions and the input size. Surplus
   image data is not checked, and with it present neither is the zlib checksum.

   IDAT compression/decompression is delegated to the vendored `sml-deflate`
   (`Zlib.deflateZlib` / `Zlib.inflateZlibMax`, RFC 1950); chunk CRC-32 uses
   `sml-deflate`'s vendored `sml-codec` `Crc32`. Encoding always uses filter
   type 0 (None) for every scanline — simple and correct, if not optimal for
   compression ratio.

   Pure Basis, no FFI/threads/clock/randomness: identical output under MLton
   and Poly/ML for the same input. *)

signature PNG =
sig
  type image =
    { width   : int
    , height  : int
    , hasAlpha : bool
    , pixels  : Word8Vector.vector
      (* row-major, top-to-bottom; 3 bytes/pixel (RGB) if not hasAlpha,
         else 4 bytes/pixel (RGBA) *)
    }

  (* Raised by `encode` on an image it cannot write. *)
  exception Invalid of string

  (* Decode a PNG byte stream. Total: malformed or unsupported input -> NONE. *)
  val decode : Word8Vector.vector -> image option

  (* Encode an image to a PNG byte stream (color type 2 or 6, 8-bit depth,
     non-interlaced, filter type 0, zlib-compressed IDAT). Raises `Invalid`
     if width or height is below 1, if the image is over the size limit
     above, or if the length of `pixels` does not match. *)
  val encode : image -> Word8Vector.vector
end
