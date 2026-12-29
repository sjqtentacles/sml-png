(* Tests for sml-png.

   Primary correctness test: encode a small, programmatically-constructed
   image and decode it back, verifying every pixel matches exactly, for both
   RGB and RGBA images of several shapes. Also decodes hand-constructed PNG
   byte streams for known-good and malformed/unsupported-input cases; the
   "known-good" 1x1 fixtures were generated with CPython's `zlib` module
   (a reference RFC-1950 implementation independent of this codec) via:

     python3 -c "import struct,zlib; ..."   (see comments below each vector)

   so decoding them exercises this library's chunk parsing, zlib inflate
   wiring, and un-filtering against bytes this codec did not produce. *)

structure Tests =
struct
  open Harness
  structure W8V = Word8Vector

  fun w8vToIntList v = List.map Word8.toInt (W8V.foldr (op ::) [] v)
  fun intListToStr xs = "[" ^ String.concatWith "," (List.map Int.toString xs) ^ "]"
  fun checkPixels name (expected, actual) =
    checkIntList name (w8vToIntList expected, w8vToIntList actual)

  (* Deterministic test pattern generator: r/g/b/(a) derived only from (x,y),
     so identical on every run and both compilers. *)
  fun rgbImage (w, h) =
    let
      fun sample k =
        let
          val px = k div 3
          val ch = k mod 3
          val x = px mod w
          val y = px div w
        in
          case ch of
            0 => Word8.fromInt ((x * 37 + y * 11) mod 256)
          | 1 => Word8.fromInt ((x * 53 + y * 97) mod 256)
          | _ => Word8.fromInt ((x + y * 7) mod 256)
        end
    in { width = w, height = h, hasAlpha = false, pixels = W8V.tabulate (3 * w * h, sample) } end

  fun rgbaImage (w, h) =
    let
      fun sample k =
        let
          val px = k div 4
          val ch = k mod 4
          val x = px mod w
          val y = px div w
        in
          case ch of
            0 => Word8.fromInt ((x * 29 + y * 13) mod 256)
          | 1 => Word8.fromInt ((x * 61 + y * 3) mod 256)
          | 2 => Word8.fromInt ((x * 5 + y * 71) mod 256)
          | _ => Word8.fromInt ((x * 17 + y * 23 + 4) mod 256)
        end
    in { width = w, height = h, hasAlpha = true, pixels = W8V.tabulate (4 * w * h, sample) } end

  fun roundTrip name img =
    let
      val bytes = Png.encode img
      val decoded = Png.decode bytes
    in
      case decoded of
        NONE => check (name ^ ": decode succeeds") false
      | SOME d =>
          ( checkInt  (name ^ ": width")    (#width img, #width d)
          ; checkInt  (name ^ ": height")   (#height img, #height d)
          ; checkBool (name ^ ": hasAlpha") (#hasAlpha img, #hasAlpha d)
          ; checkPixels (name ^ ": pixels") (#pixels img, #pixels d)
          )
    end

  (* Build PNG streams chunk by chunk, with valid CRCs. *)
  fun be32 (w : Word32.word) =
    W8V.tabulate (4, fn i =>
      Word8.fromInt (Word32.toInt
        (Word32.andb (Word32.>> (w, Word.fromInt (24 - 8 * i)), 0wxFF))))
  fun chunk (typ, data) =
    W8V.concat
      [ be32 (Word32.fromInt (W8V.length data)), Byte.stringToBytes typ, data
      , be32 (Crc32.crc (typ ^ Byte.bytesToString data)) ]
  fun png chunks =
    W8V.concat
      (W8V.fromList [0wx89, 0wx50, 0wx4E, 0wx47, 0wx0D, 0wx0A, 0wx1A, 0wx0A]
       :: List.map chunk chunks)
  fun ihdrRgb (w, h) =
    ("IHDR", W8V.concat [be32 w, be32 h, W8V.fromList [0w8, 0w2, 0w0, 0w0, 0w0]])
  fun zlib bytes =
    Byte.stringToBytes
      (Zlib.deflateZlib {level = 9} (String.implode (List.map Char.chr bytes)))

  fun runAll () =
    let
      (* ---------------------------------------------------------------
         Known-good decode: hand-constructed 1x1 PNGs, built with CPython's
         reference zlib (independent of this codec's own deflate/inflate).
         python3 -c "
           import struct, zlib
           def chunk(tag, data):
               return (struct.pack('>I', len(data)) + tag + data
                       + struct.pack('>I', zlib.crc32(tag+data) & 0xffffffff))
           ihdr = struct.pack('>IIBBBBB', 1, 1, 8, 2, 0, 0, 0)
           raw = bytes([0, 255, 0, 0])   # filter None, then R=255 G=0 B=0
           idat = zlib.compress(raw, 9)
           png = (b'\\x89PNG\\r\\n\\x1a\\n' + chunk(b'IHDR', ihdr)
                  + chunk(b'IDAT', idat) + chunk(b'IEND', b''))
         "
         --------------------------------------------------------------- *)
      val () = section "decode: known-good 1x1 red RGB (reference zlib)"
      val goodRedPng =
        W8V.fromList
          [0wx89, 0wx50, 0wx4E, 0wx47, 0wx0D, 0wx0A, 0wx1A, 0wx0A, 0wx00, 0wx00, 0wx00, 0wx0D,
           0wx49, 0wx48, 0wx44, 0wx52, 0wx00, 0wx00, 0wx00, 0wx01, 0wx00, 0wx00, 0wx00, 0wx01,
           0wx08, 0wx02, 0wx00, 0wx00, 0wx00, 0wx90, 0wx77, 0wx53, 0wxDE, 0wx00, 0wx00, 0wx00,
           0wx0C, 0wx49, 0wx44, 0wx41, 0wx54, 0wx78, 0wxDA, 0wx63, 0wxF8, 0wxCF, 0wxC0, 0wx00,
           0wx00, 0wx03, 0wx01, 0wx01, 0wx00, 0wxF7, 0wx03, 0wx41, 0wx43, 0wx00, 0wx00, 0wx00,
           0wx00, 0wx49, 0wx45, 0wx4E, 0wx44, 0wxAE, 0wx42, 0wx60, 0wx82]
      val () =
        case Png.decode goodRedPng of
          NONE => check "decodes to SOME" false
        | SOME img =>
            ( checkInt  "width"    (1, #width img)
            ; checkInt  "height"   (1, #height img)
            ; checkBool "hasAlpha" (false, #hasAlpha img)
            ; checkPixels "pixel = red (255,0,0)" (W8V.fromList [0wxFF, 0w0, 0w0], #pixels img)
            )

      val () = section "decode: malformed / unsupported input -> NONE"
      val () = check "empty vector" (Png.decode (W8V.fromList []) = NONE)
      val () = check "too short (just part of signature)"
                 (Png.decode (W8V.fromList [0wx89, 0wx50, 0wx4E]) = NONE)
      val () = check "wrong signature bytes"
                 (Png.decode
                    (W8V.tabulate (W8V.length goodRedPng,
                       fn 0 => 0wx00 | i => W8V.sub (goodRedPng, i))) = NONE)

      (* corrupted IDAT byte, CRC left stale -> CRC check must catch it.
         python: same as above but `raw` had one payload byte XORed with 0xFF
         after computing `idat`, so the recorded CRC-32 no longer matches. *)
      val corruptedCrcPng =
        W8V.fromList
          [0wx89, 0wx50, 0wx4E, 0wx47, 0wx0D, 0wx0A, 0wx1A, 0wx0A, 0wx00, 0wx00, 0wx00, 0wx0D,
           0wx49, 0wx48, 0wx44, 0wx52, 0wx00, 0wx00, 0wx00, 0wx01, 0wx00, 0wx00, 0wx00, 0wx01,
           0wx08, 0wx02, 0wx00, 0wx00, 0wx00, 0wx90, 0wx77, 0wx53, 0wxDE, 0wx00, 0wx00, 0wx00,
           0wx0C, 0wx49, 0wx44, 0wx41, 0wx54, 0wx87, 0wxDA, 0wx63, 0wxF8, 0wxCF, 0wxC0, 0wx00,
           0wx00, 0wx03, 0wx01, 0wx01, 0wx00, 0wxF7, 0wx03, 0wx41, 0wx43, 0wx00, 0wx00, 0wx00,
           0wx00, 0wx49, 0wx45, 0wx4E, 0wx44, 0wxAE, 0wx42, 0wx60, 0wx82]
      val () = check "corrupted chunk CRC rejected" (Png.decode corruptedCrcPng = NONE)

      (* color type 3 (palette), 1x1, valid CRCs -- unsupported color type.
         python: ihdr colorType=3, PLTE chunk with one entry, IDAT is a
         single palette-index byte 0. *)
      val palettePng =
        W8V.fromList
          [0wx89, 0wx50, 0wx4E, 0wx47, 0wx0D, 0wx0A, 0wx1A, 0wx0A, 0wx00, 0wx00, 0wx00, 0wx0D,
           0wx49, 0wx48, 0wx44, 0wx52, 0wx00, 0wx00, 0wx00, 0wx01, 0wx00, 0wx00, 0wx00, 0wx01,
           0wx08, 0wx03, 0wx00, 0wx00, 0wx00, 0wx28, 0wxCB, 0wx34, 0wxBB, 0wx00, 0wx00, 0wx00,
           0wx03, 0wx50, 0wx4C, 0wx54, 0wx45, 0wx00, 0wx00, 0wx00, 0wxA7, 0wx7A, 0wx3D, 0wxDA,
           0wx00, 0wx00, 0wx00, 0wx0A, 0wx49, 0wx44, 0wx41, 0wx54, 0wx78, 0wxDA, 0wx63, 0wx60,
           0wx00, 0wx00, 0wx00, 0wx02, 0wx00, 0wx01, 0wxE5, 0wx27, 0wxDE, 0wxFC, 0wx00, 0wx00,
           0wx00, 0wx00, 0wx49, 0wx45, 0wx4E, 0wx44, 0wxAE, 0wx42, 0wx60, 0wx82]
      val () = check "palette color type (3) rejected" (Png.decode palettePng = NONE)

      (* 16-bit depth, color type 2, 1x1, valid CRCs -- unsupported bit depth. *)
      val bitDepth16Png =
        W8V.fromList
          [0wx89, 0wx50, 0wx4E, 0wx47, 0wx0D, 0wx0A, 0wx1A, 0wx0A, 0wx00, 0wx00, 0wx00, 0wx0D,
           0wx49, 0wx48, 0wx44, 0wx52, 0wx00, 0wx00, 0wx00, 0wx01, 0wx00, 0wx00, 0wx00, 0wx01,
           0wx10, 0wx02, 0wx00, 0wx00, 0wx00, 0wxC0, 0wxE7, 0wx8F, 0wx9D, 0wx00, 0wx00, 0wx00,
           0wx0D, 0wx49, 0wx44, 0wx41, 0wx54, 0wx78, 0wxDA, 0wx63, 0wx60, 0wxF8, 0wxCF, 0wx00,
           0wx04, 0wx00, 0wx05, 0wx02, 0wx01, 0wx00, 0wx34, 0wx22, 0wxAB, 0wxC5, 0wx00, 0wx00,
           0wx00, 0wx00, 0wx49, 0wx45, 0wx4E, 0wx44, 0wxAE, 0wx42, 0wx60, 0wx82]
      val () = check "16-bit depth rejected" (Png.decode bitDepth16Png = NONE)

      (* Adam7 interlace method = 1, 1x1, color type 2 -- unsupported. *)
      val interlacedPng =
        W8V.fromList
          [0wx89, 0wx50, 0wx4E, 0wx47, 0wx0D, 0wx0A, 0wx1A, 0wx0A, 0wx00, 0wx00, 0wx00, 0wx0D,
           0wx49, 0wx48, 0wx44, 0wx52, 0wx00, 0wx00, 0wx00, 0wx01, 0wx00, 0wx00, 0wx00, 0wx01,
           0wx08, 0wx02, 0wx00, 0wx00, 0wx01, 0wxE7, 0wx70, 0wx63, 0wx48, 0wx00, 0wx00, 0wx00,
           0wx0C, 0wx49, 0wx44, 0wx41, 0wx54, 0wx78, 0wxDA, 0wx63, 0wxF8, 0wxCF, 0wxC0, 0wx00,
           0wx00, 0wx03, 0wx01, 0wx01, 0wx00, 0wxF7, 0wx03, 0wx41, 0wx43, 0wx00, 0wx00, 0wx00,
           0wx00, 0wx49, 0wx45, 0wx4E, 0wx44, 0wxAE, 0wx42, 0wx60, 0wx82]
      val () = check "interlaced (Adam7) rejected" (Png.decode interlacedPng = NONE)

      val () = check "missing IEND / truncated after IHDR"
                 (Png.decode
                    (W8V.tabulate (33, fn i => W8V.sub (goodRedPng, i))) = NONE)

      (* --------------------- chunk structure ---------------------
         All of these carry valid CRCs and the 1x1 red pixel. *)
      val () = section "decode: chunk structure"
      val none = W8V.fromList []
      val ihdr = ihdrRgb (0w1, 0w1)
      val iend = ("IEND", none)
      val redZ = zlib [0, 255, 0, 0]
      val idat = ("IDAT", redZ)
      val idatA = ("IDAT", W8V.tabulate (4, fn i => W8V.sub (redZ, i)))
      val idatB = ("IDAT", W8V.tabulate (W8V.length redZ - 4,
                                         fn i => W8V.sub (redZ, i + 4)))
      fun isRed chunks =
        case Png.decode (png chunks) of
          SOME { width = 1, height = 1, hasAlpha = false, pixels } =>
            pixels = W8V.fromList [0wxFF, 0w0, 0w0]
        | _ => false
      fun rejected chunks = Png.decode (png chunks) = NONE
      val () = check "single IDAT accepted" (isRed [ihdr, idat, iend])
      val () = check "consecutive IDAT chunks are joined"
                 (isRed [ihdr, idatA, ("IDAT", none), idatB, iend])
      val () = check "PLTE and ancillary chunks skipped"
                 (isRed [ihdr, ("gAMA", be32 0w45455),
                         ("PLTE", W8V.fromList [0w1, 0w2, 0w3]), idat,
                         ("tEXt", Byte.stringToBytes "k\000v"), iend])
      val () = check "bytes after IEND ignored"
                 (case Png.decode (W8V.concat [png [ihdr, idat, iend],
                                               W8V.fromList [0w1, 0w2]]) of
                    SOME _ => true | NONE => false)
      val () = check "unknown critical chunk rejected"
                 (rejected [ihdr, ("ABCD", none), idat, iend])
      val () = check "IDAT chunks split by another chunk rejected"
                 (rejected [ihdr, idatA, ("tEXt", none), idatB, iend])
      val () = check "second IHDR rejected" (rejected [ihdr, ihdr, idat, iend])
      val () = check "IHDR not first rejected"
                 (rejected [("tEXt", none), ihdr, idat, iend])
      val () = check "14-byte IHDR rejected"
                 (rejected [("IHDR", W8V.concat [#2 ihdr, W8V.fromList [0w0]]), idat, iend])
      val () = check "data in IEND ignored"
                 (isRed [ihdr, idat, ("IEND", W8V.fromList [0w0])])
      val () = check "IDAT chunks after the image data ignored"
                 (isRed [ihdr, idat, ("tEXt", none), ("IDAT", none), iend]
                  andalso isRed [ihdr, idat, ("tEXt", none), idat, iend])
      val () = check "chunk type with a non-letter rejected"
                 (rejected [ihdr, ("a1cd", none), idat, iend])

      val () = section "decode: image data size"
      val () = check "surplus image data ignored"
                 (isRed [ihdr, ("IDAT", zlib [0, 255, 0, 0, 9, 9, 9]), iend]
                  andalso isRed [ihdr, ("IDAT", zlib [0, 255, 0, 0, 0]), iend])
      (* Fixed-Huffman block: a zero byte, then matches of length 258 at
         distance 1, 8 to every 13 bytes, with no end: 26 KB that inflate to
         4 MB and then break off. `decode` must stop after 4 bytes. *)
      val endless =
        ("IDAT", Byte.stringToBytes
           ("\120\156\099" ^ String.concat (List.tabulate (2000, fn _ =>
              "\024\005\163\096\020\140\130\081\048\010\070\193\040"))))
      val () = check "inflating stops once the image is complete"
                 (case Png.decode (png [ihdr, endless, iend]) of
                    SOME { width = 1, height = 1, hasAlpha = false, pixels } =>
                      pixels = W8V.fromList [0w0, 0w0, 0w0]
                  | _ => false)
      val () = check "wrong Adler-32 after exactly the image data rejected"
                 (rejected
                    [ihdr, ("IDAT", W8V.tabulate (W8V.length redZ, fn i =>
                               if i = W8V.length redZ - 1
                               then Word8.xorb (W8V.sub (redZ, i), 0w1)
                               else W8V.sub (redZ, i))), iend])
      val () = check "short image data rejected"
                 (rejected [ihdr, ("IDAT", zlib [0, 255, 0]), iend])
      val () = check "dimensions over the size limit rejected"
                 (List.all (fn d => rejected [ihdrRgb d, idat, iend])
                    [(0wx7FFFFFFF, 0wx7FFFFFFF), (0wx7FFFFFFF, 0w1),
                     (0wx80000000, 0w1), (0wxFFFFFFFF, 0wxFFFFFFFF), (0w0, 0w1)])

      (* --------------------- round trip: RGB --------------------- *)
      val () = section "round trip: RGB (color type 2)"
      val () = roundTrip "1x1 RGB"   (rgbImage (1, 1))
      val () = roundTrip "4x4 RGB"   (rgbImage (4, 4))
      val () = roundTrip "8x8 RGB"   (rgbImage (8, 8))
      val () = roundTrip "5x3 RGB (non-square)" (rgbImage (5, 3))
      val () = roundTrip "1x9 RGB (single column)" (rgbImage (1, 9))
      val () = roundTrip "9x1 RGB (single row)" (rgbImage (9, 1))
      val () = roundTrip "16x16 RGB" (rgbImage (16, 16))

      (* --------------------- round trip: RGBA --------------------- *)
      val () = section "round trip: RGBA (color type 6)"
      val () = roundTrip "1x1 RGBA" (rgbaImage (1, 1))
      val () = roundTrip "4x4 RGBA" (rgbaImage (4, 4))
      val () = roundTrip "8x8 RGBA" (rgbaImage (8, 8))
      val () = roundTrip "6x10 RGBA (non-square)" (rgbaImage (6, 10))
      val () = roundTrip "16x16 RGBA" (rgbaImage (16, 16))

      (* --------------------- round trip: flat / solid images ---------
         Exercises the Sub/Up/Average/Paeth filters against long runs of
         identical bytes and the deflate encoder's match finding. *)
      val () = section "round trip: solid-color images"
      val solidRgb : Png.image =
        { width = 6, height = 6, hasAlpha = false,
          pixels = W8V.tabulate (3 * 6 * 6, fn i => case i mod 3 of 0 => 0wx10 | 1 => 0wx80 | _ => 0wxF0) }
      val () = roundTrip "6x6 solid RGB" solidRgb
      val solidRgba : Png.image =
        { width = 5, height = 5, hasAlpha = true,
          pixels = W8V.tabulate (4 * 5 * 5, fn i => if i mod 4 = 3 then 0wx7F else 0w0) }
      val () = roundTrip "5x5 solid RGBA (mid alpha)" solidRgba

      (* --------------------- encode: structural sanity --------------- *)
      val () = section "encode: structural sanity"
      fun invalid (w, h, len) =
        (Png.encode { width = w, height = h, hasAlpha = false
                    , pixels = W8V.tabulate (len, fn _ => 0w0) }; false)
        handle Png.Invalid _ => true
      val () = check "zero dimensions raise Invalid"
                 (List.all invalid [(0, 0, 0), (0, 5, 0), (5, 0, 0)])
      val () = check "negative dimensions raise Invalid"
                 (List.all invalid [(~1, 1, 0), (1, ~1, 0), (~1, ~1, 3)])
      val () = check "pixel length mismatch raises Invalid"
                 (List.all invalid [(1, 1, 2), (1, 1, 4), (2, 1, 3)])
      val () = check "oversized dimensions raise Invalid"
                 (List.all invalid [(1073741824, 1, 0), (1, 1073741824, 0),
                                    (715827882, 1, 0), (65536, 65536, 0)])
      val enc = Png.encode (rgbImage (4, 4))
      val () = checkPixels "PNG signature"
                 (W8V.fromList [0wx89,0wx50,0wx4E,0wx47,0wx0D,0wx0A,0wx1A,0wx0A],
                  W8V.tabulate (8, fn i => W8V.sub (enc, i)))
      val () = checkPixels "IHDR chunk type tag"
                 (W8V.fromList [0wx49,0wx48,0wx44,0wx52],
                  W8V.tabulate (4, fn i => W8V.sub (enc, 12 + i)))
      val () = check "ends with IEND chunk type"
                 (let val n = W8V.length enc
                  in W8V.tabulate (4, fn i => W8V.sub (enc, n - 8 + i))
                     = W8V.fromList [0wx49,0wx45,0wx4E,0wx44]
                  end)
    in
      Harness.run ()
    end

  val run = runAll
end
