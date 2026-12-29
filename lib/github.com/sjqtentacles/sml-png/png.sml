(* png.sml

   Implementation of the PNG signature. See png.sig for scope (8-bit depth,
   non-interlaced, color type 2 RGB / 6 RGBA only). IDAT zlib
   compression/decompression is delegated to the vendored `Zlib`
   (`sml-deflate`); chunk CRC-32 uses the vendored `Crc32` (`sml-codec`,
   pulled in transitively by `sml-deflate`). *)

structure Png :> PNG =
struct
  structure W8  = Word8
  structure W8V = Word8Vector
  structure W8A = Word8Array
  structure W32 = Word32

  type image =
    { width : int, height : int, hasAlpha : bool, pixels : Word8Vector.vector }

  (* Any parse/structural problem anywhere in `decode'` short-circuits to
     this, and the top-level `decode` wrapper turns it (and any Basis
     exception from an out-of-range access, e.g. `Subscript`) into `NONE`. *)
  exception Malformed

  exception Invalid of string

  fun b2i (b : W8.word) = W8.toInt b
  fun i2b (i : int) : W8.word = W8.fromInt i

  val sig8 : W8.word list =
    [0wx89, 0wx50, 0wx4E, 0wx47, 0wx0D, 0wx0A, 0wx1A, 0wx0A]

  fun u8 (v, i) = W8V.sub (v, i)

  fun u32be (v, i) : W32.word =
    W32.orb (W32.<< (W32.fromInt (b2i (u8 (v, i))), 0w24),
    W32.orb (W32.<< (W32.fromInt (b2i (u8 (v, i + 1))), 0w16),
    W32.orb (W32.<< (W32.fromInt (b2i (u8 (v, i + 2))), 0w8),
                      W32.fromInt (b2i (u8 (v, i + 3))))))

  fun be32w (w : W32.word) : W8.word list =
    [i2b (W32.toInt (W32.andb (W32.>> (w, 0w24), 0wxFF))),
     i2b (W32.toInt (W32.andb (W32.>> (w, 0w16), 0wxFF))),
     i2b (W32.toInt (W32.andb (W32.>> (w, 0w8), 0wxFF))),
     i2b (W32.toInt (W32.andb (w, 0wxFF)))]

  fun be32i (n : int) : W8.word list = be32w (W32.fromInt n)

  (* Size of the filtered image data, height * (1 + width * bpp), or NONE if
     it is over 2^31 - 1. Never overflows, so both compilers agree.
     Requires width, height >= 1. *)
  val maxRaw = 0x7FFFFFFF
  fun rawSize (width, height, bpp) =
    if width > (maxRaw - 1) div bpp then NONE
    else
      let val row = width * bpp + 1
      in if height > maxRaw div row then NONE else SOME (height * row) end

  (* A 4-byte length or dimension; PNG limits these to 2^31 - 1. *)
  fun u31be (v, i) =
    let val w = u32be (v, i)
    in if w > 0wx7FFFFFFF then raise Malformed else W32.toInt w end

  (* ---------------- Paeth predictor (PNG spec 9.4) ---------------- *)
  fun paeth (a, b, c) =
    let
      val p = a + b - c
      val pa = Int.abs (p - a)
      val pb = Int.abs (p - b)
      val pc = Int.abs (p - c)
    in
      if pa <= pb andalso pa <= pc then a
      else if pb <= pc then b
      else c
    end

  (* ---------------- chunk framing ---------------- *)

  (* [(type, data)] in file order, plus a check that every chunk's stored
     CRC-32 (over type ++ data) matches. Raises Malformed on any mismatch,
     truncation, or bad signature. *)
  fun readChunks v =
    let
      val n = W8V.length v
      val () = if n < 8 then raise Malformed else ()
      val () =
        if List.all (fn i => u8 (v, i) = List.nth (sig8, i)) (List.tabulate (8, fn i => i))
        then () else raise Malformed
      fun loop (pos, acc) =
        if pos + 12 > n then raise Malformed (* need len+type+crc at least *)
        else
          let
            val len = u31be (v, pos)
            val () = if len > n - pos - 12 then raise Malformed else ()
            val typeStart = pos + 4
            val dataStart = pos + 8
            val dataEnd = dataStart + len
            val crcPos = dataEnd
            val typ =
              Byte.bytesToString (W8V.tabulate (4, fn i => u8 (v, typeStart + i)))
            val data = W8V.tabulate (len, fn i => u8 (v, dataStart + i))
            val storedCrc = u32be (v, crcPos)
            val computedCrc = Crc32.crc (typ ^ Byte.bytesToString data)
            val () = if storedCrc <> computedCrc then raise Malformed else ()
            val acc' = (typ, data) :: acc
          in
            if typ = "IEND" then List.rev acc'
            else loop (crcPos + 4, acc')
          end
    in loop (8, []) end

  (* Structure of the chunk list (PNG 5.3-5.6): IHDR first and only there,
     types made of ASCII letters, no critical chunk (uppercase first letter)
     that is not known. Returns the IHDR data and the data of the first run
     of consecutive IDAT chunks. As in libpng, IDAT chunks after that run and
     data in IEND are ignored: image data split by another chunk is then
     incomplete and fails to inflate. `readChunks` stops at IEND. *)
  fun splitChunks (("IHDR", ihdr) :: rest) =
        let
          fun isLetter c = Char.isAscii c andalso Char.isAlpha c
          fun check (typ, _) =
            if not (List.all isLetter (String.explode typ)) then raise Malformed
            else if Char.isUpper (String.sub (typ, 0))
                    andalso typ <> "PLTE" andalso typ <> "IDAT"
                    andalso typ <> "IEND" then raise Malformed
            else ()
          fun isIdat (typ, _) = typ = "IDAT"
          fun skip [] = []
            | skip (c :: cs) = if isIdat c then c :: cs else skip cs
          fun take (acc, []) = List.rev acc
            | take (acc, c :: cs) =
                if isIdat c then take (#2 c :: acc, cs) else List.rev acc
          val () = List.app check rest
        in
          (ihdr, take ([], skip rest))
        end
    | splitChunks _ = raise Malformed

  fun makeChunk (typ : string, payload : W8V.vector) : W8V.vector =
    let
      val crc = Crc32.crc (typ ^ Byte.bytesToString payload)
      val header = W8V.fromList (be32i (W8V.length payload))
      val typB = Byte.stringToBytes typ
    in W8V.concat [header, typB, payload, W8V.fromList (be32w crc)] end

  (* ---------------- IHDR ---------------- *)

  type ihdr =
    { width : int, height : int, bitDepth : int, colorType : int
    , interlace : int }

  fun parseIhdr (data : W8V.vector) : ihdr =
    let
      val () = if W8V.length data <> 13 then raise Malformed else ()
      val width = u31be (data, 0)
      val height = u31be (data, 4)
      val bitDepth = b2i (u8 (data, 8))
      val colorType = b2i (u8 (data, 9))
      val compression = b2i (u8 (data, 10))
      val filterMethod = b2i (u8 (data, 11))
      val interlace = b2i (u8 (data, 12))
      val () = if width <= 0 orelse height <= 0 then raise Malformed else ()
      val () = if compression <> 0 orelse filterMethod <> 0 then raise Malformed else ()
    in
      { width = width, height = height, bitDepth = bitDepth
      , colorType = colorType, interlace = interlace }
    end

  (* channels per pixel for the color types this library supports *)
  fun channelsOf 2 = 3   (* RGB *)
    | channelsOf 6 = 4   (* RGBA *)
    | channelsOf _ = raise Malformed

  (* ---------------- scanline un-filtering (decode) ---------------- *)

  (* `raw` is the inflated IDAT stream: at least height * (1 + stride) bytes,
     each scanline prefixed with its filter-type byte. Returns the reconstructed
     pixel bytes, height * stride, filters undone in place per PNG 9. *)
  fun unfilter (raw : W8V.vector, width, height, bpp) =
    let
      val stride = width * bpp
      val out = W8A.array (height * stride, 0w0 : W8.word)
      fun outAt (row, i) = b2i (W8A.sub (out, row * stride + i))
      fun loopRow y =
        if y >= height then ()
        else
          let
            val base = y * (stride + 1)
            val ft = b2i (u8 (raw, base))
            fun recon i =
              if i >= stride then ()
              else
                let
                  val x = b2i (u8 (raw, base + 1 + i))
                  val a = if i >= bpp then outAt (y, i - bpp) else 0
                  val b = if y > 0 then outAt (y - 1, i) else 0
                  val c = if y > 0 andalso i >= bpp then outAt (y - 1, i - bpp) else 0
                  val r =
                    case ft of
                      0 => x
                    | 1 => x + a
                    | 2 => x + b
                    | 3 => x + (a + b) div 2
                    | 4 => x + paeth (a, b, c)
                    | _ => raise Malformed
                in
                  W8A.update (out, y * stride + i, i2b (r mod 256));
                  recon (i + 1)
                end
          in recon 0; loopRow (y + 1) end
      val () = loopRow 0
    in W8A.vector out end

  (* ---------------- top-level decode ---------------- *)

  fun decode' (v : W8V.vector) : image =
    let
      val (ihdrData, idats) = splitChunks (readChunks v)
      val { width, height, bitDepth, colorType, interlace } = parseIhdr ihdrData
      val () = if bitDepth <> 8 then raise Malformed else ()
      val () = if interlace <> 0 then raise Malformed else ()
      val channels = channelsOf colorType   (* raises Malformed for unsupported types *)
      val expected =
        case rawSize (width, height, channels) of
          SOME n => n
        | NONE => raise Malformed
      val idatBytes = W8V.concat idats
      val () = if W8V.length idatBytes = 0 then raise Malformed else ()
      (* bytes past the last scanline are ignored, as libpng does; stopping
         there also keeps a small hostile stream from filling memory *)
      val rawStr =
        case Zlib.inflateZlibMax {max = expected} (Byte.bytesToString idatBytes) of
          SOME {output, ...} => output
        | NONE => raise Malformed
      val () = if String.size rawStr < expected then raise Malformed else ()
      val raw = Byte.stringToBytes rawStr
      val pixels = unfilter (raw, width, height, channels)
    in
      { width = width, height = height, hasAlpha = (colorType = 6), pixels = pixels }
    end

  fun decode (v : W8V.vector) : image option =
    SOME (decode' v) handle _ => NONE

  (* ---------------- encode ---------------- *)

  fun encode ({ width, height, hasAlpha, pixels } : image) : W8V.vector =
    let
      val bpp = if hasAlpha then 4 else 3
      val colorType = if hasAlpha then 6 else 2
      val () =
        if width < 1 orelse height < 1
        then raise Invalid "width and height must be at least 1" else ()
      val rawLen =
        case rawSize (width, height, bpp) of
          SOME n => n
        | NONE => raise Invalid "image too large"
      val stride = width * bpp
      val () =
        if W8V.length pixels <> stride * height
        then raise Invalid "length of pixels does not match the dimensions"
        else ()
      (* filter type 0 (None) for every scanline: prepend a 0 byte per row *)
      val raw =
        W8V.tabulate (rawLen,
          fn k =>
            let val row = k div (stride + 1)
                val col = k mod (stride + 1)
            in if col = 0 then 0w0 else W8V.sub (pixels, row * stride + (col - 1)) end)
      val zlibStr = Zlib.deflateZlib { level = 9 } (Byte.bytesToString raw)
      val idatPayload = Byte.stringToBytes zlibStr
      val ihdrPayload =
        W8V.fromList
          (be32i width @ be32i height
           @ [i2b 8, i2b colorType, i2b 0, i2b 0, i2b 0])
    in
      W8V.concat
        [ W8V.fromList sig8
        , makeChunk ("IHDR", ihdrPayload)
        , makeChunk ("IDAT", idatPayload)
        , makeChunk ("IEND", W8V.fromList [])
        ]
    end
end
