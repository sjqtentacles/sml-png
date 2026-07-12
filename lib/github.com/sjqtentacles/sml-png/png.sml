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
            val len = W32.toInt (u32be (v, pos))
            val () = if len < 0 then raise Malformed else ()
            val typeStart = pos + 4
            val dataStart = pos + 8
            val dataEnd = dataStart + len
            val crcPos = dataEnd
            val () = if crcPos + 4 > n then raise Malformed else ()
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
      val () = if W8V.length data < 13 then raise Malformed else ()
      val width = W32.toInt (u32be (data, 0))
      val height = W32.toInt (u32be (data, 4))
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

  (* `raw` is the inflated IDAT stream: height * (1 + stride) bytes, each
     scanline prefixed with its filter-type byte. Returns the reconstructed
     pixel bytes, height * stride, filters undone in place per PNG 9. *)
  fun unfilter (raw : W8V.vector, width, height, bpp) =
    let
      val stride = width * bpp
      val expected = height * (stride + 1)
      val () = if W8V.length raw < expected then raise Malformed else ()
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
      val chunks = readChunks v
      val ihdrData =
        case chunks of
          (("IHDR", data) :: _) => data
        | _ => raise Malformed
      val { width, height, bitDepth, colorType, interlace } = parseIhdr ihdrData
      val () = if bitDepth <> 8 then raise Malformed else ()
      val () = if interlace <> 0 then raise Malformed else ()
      val channels = channelsOf colorType   (* raises Malformed for unsupported types *)
      val idatBytes =
        W8V.concat (List.map #2 (List.filter (fn (t, _) => t = "IDAT") chunks))
      val () = if W8V.length idatBytes = 0 then raise Malformed else ()
      val rawStr =
        case Zlib.inflateZlib (Byte.bytesToString idatBytes) of
          SOME s => s
        | NONE => raise Malformed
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
      val stride = width * bpp
      val () =
        if width < 0 orelse height < 0 orelse W8V.length pixels <> stride * height
        then raise Malformed
        else ()
      (* filter type 0 (None) for every scanline: prepend a 0 byte per row *)
      val rawLen = height * (stride + 1)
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
