(* sml-png demo: build a 64x64 RGBA test pattern (concentric rings over a
   diagonal gradient, so there's plenty of both flat runs and gradients for
   the filters/deflate to work with), encode it to PNG, decode the bytes
   straight back, and verify the round trip is lossless -- then write the
   PNG to assets/demo.png for inspection.

   Everything is integer arithmetic, so the image -- and therefore the PNG
   bytes -- are byte-identical under MLton and Poly/ML. *)

val w = 64
val h = 64

fun isqrt n =
  let fun lp (x, y) = if y < x then lp ((x + n div x) div 2, x) else x
  in if n <= 0 then 0 else lp (n, n + 1) end

fun clamp v = if v < 0 then 0 else if v > 255 then 255 else v

fun pixel (x, y) =
  let
    val cx = w div 2 and cy = h div 2
    val dx = x - cx and dy = y - cy
    val d = isqrt (dx * dx + dy * dy)
    val ring = (d div 6) mod 2 = 0
    val r = clamp (x * 255 div w)
    val g = clamp (y * 255 div h)
    val b = clamp (255 - (x + y) * 255 div (w + h))
    val a = if ring then 255 else 160
  in (r, g, b, a) end

val image : Png.image =
  let
    val data = Word8Array.array (4 * w * h, 0w0)
    fun lp p =
      if p >= w * h then ()
      else
        let
          val x = p mod w and y = p div w
          val (r, g, b, a) = pixel (x, y)
          val base = p * 4
        in
          Word8Array.update (data, base, Word8.fromInt r);
          Word8Array.update (data, base + 1, Word8.fromInt g);
          Word8Array.update (data, base + 2, Word8.fromInt b);
          Word8Array.update (data, base + 3, Word8.fromInt a);
          lp (p + 1)
        end
  in
    lp 0;
    { width = w, height = h, hasAlpha = true, pixels = Word8Array.vector data }
  end

val pngBytes = Png.encode image
val decoded = Png.decode pngBytes
val lossless =
  case decoded of
    NONE => false
  | SOME d =>
      #pixels d = #pixels image
      andalso #width d = w andalso #height d = h andalso #hasAlpha d = true

val () =
  let val os = BinIO.openOut "assets/demo.png"
  in BinIO.output (os, pngBytes); BinIO.closeOut os end

val rawBytes = 4 * w * h
val pngLen = Word8Vector.length pngBytes
val permille = pngLen * 1000 div rawBytes

val () =
  print
    ( "round-trip lossless: " ^ Bool.toString lossless ^ "\n"
    ^ "wrote assets/demo.png (" ^ Int.toString pngLen ^ " bytes, "
    ^ Int.toString w ^ "x" ^ Int.toString h ^ ", RGBA)\n"
    ^ "raw RGBA: " ^ Int.toString rawBytes ^ " bytes -> PNG "
    ^ Int.toString pngLen ^ " bytes ("
    ^ Int.toString (permille div 10) ^ "." ^ Int.toString (permille mod 10)
    ^ "% of raw)\n" )
