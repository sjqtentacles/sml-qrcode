(* raster.sml

   Implementation of RASTER: a small, pure 2D rasterizer over the sml-image
   RGBA8 representation.

   Strategy: each public op materializes the input image's bytes into a fresh
   mutable Word8Array, mutates it while drawing (clipping to bounds), then
   freezes it back into a new immutable `image`.  This keeps the public API
   purely functional while drawing a shape is O(pixels) rather than allocating
   a whole new vector per pixel.

   Shapes are cut down to the canvas before any pixel is visited, and geometry
   that can exceed a fixed-width `int` (MLton's default has 32 bits) is done in
   LargeInt, so neither the size nor the position of a shape can raise. *)

structure Raster :> RASTER =
struct
  type image = Image.image
  type rgba8 = Image.rgba8

  structure W8  = Word8
  structure W8V = Word8Vector
  structure W8A = Word8Array
  structure L   = LargeInt

  val big = L.fromInt

  (* --- a small mutable canvas: array of 4*w*h bytes, RGBA row-major --- *)
  type canvas = { width : int, height : int, arr : W8A.array }

  (* `image` is a public record, so its fields may disagree. *)
  fun checkImage ({ width, height, data } : image) =
    if width < 0 orelse height < 0
    then raise Image.Image "negative dimension"
    else if big (W8V.length data) <> 4 * big width * big height
    then raise Image.Image "data length does not match width*height*4"
    else ()

  fun toCanvas (img as { width, height, data } : image) : canvas =
    (checkImage img;
     { width = width, height = height,
      arr = W8A.tabulate (W8V.length data, fn i => W8V.sub (data, i)) })

  fun freeze ({ width, height, arr } : canvas) : image =
    { width = width, height = height, data = W8A.vector arr }

  (* Opaque write of one pixel, clipped to canvas bounds. *)
  fun put ({ width, height, arr } : canvas) (x, y) ({ r, g, b, a } : rgba8) =
    if x < 0 orelse y < 0 orelse x >= width orelse y >= height then ()
    else
      let val off = 4 * (y * width + x)
      in W8A.update (arr, off,     r);
         W8A.update (arr, off + 1, g);
         W8A.update (arr, off + 2, b);
         W8A.update (arr, off + 3, a)
      end

  (* As put, at LargeInt coordinates. *)
  fun putL (c as { width, height, ... } : canvas) (x, y) color =
    if x < 0 orelse y < 0 orelse x >= big width orelse y >= big height then ()
    else put c (L.toInt x, L.toInt y) color

  (* Does the box with corners (x0, y0) and (x1, y1), inclusive, meet the
     canvas? *)
  fun meets ({ width, height, ... } : canvas) (x0, y0, x1, y1) =
    x0 < big width andalso y0 < big height andalso x1 >= 0 andalso y1 >= 0

  (* Apply f to each int in lo..hi that is also in 0..size-1. *)
  fun eachWithin size (lo, hi) f =
    let
      val first = L.max (lo, 0)
      val last  = L.min (hi, big size - 1)
    in
      if first > last then ()
      else
        let
          val last = L.toInt last
          fun go i = if i > last then () else (f i; go (i + 1))
        in go (L.toInt first) end
    end

  (* Columns x0..x1 (inclusive, clipped) of canvas row y. *)
  fun hspan (c as { width, ... } : canvas) y (x0, x1) color =
    eachWithin width (x0, x1) (fn x => put c (x, y) color)

  (* Source-over blend of one straight-alpha pixel onto the existing pixel,
     clipped. With ao = 255 * (result alpha), each channel is the average of
     source and destination weighted by their shares of ao, rounded to
     nearest. Over an opaque destination that is
     (src*a + dst*(255-a) + 127) div 255. *)
  fun blend ({ width, height, arr } : canvas) (x, y) ({ r, g, b, a } : rgba8) =
    if x < 0 orelse y < 0 orelse x >= width orelse y >= height orelse a = 0w0
    then ()
    else
      let
        val off = 4 * (y * width + x)
        val ws = 255 * W8.toInt a
        val wd = W8.toInt (W8A.sub (arr, off + 3)) * (255 - W8.toInt a)
        val ao = ws + wd
        fun comp (i, sv) =
          W8A.update (arr, off + i,
            W8.fromInt ((W8.toInt sv * ws + W8.toInt (W8A.sub (arr, off + i)) * wd
                         + ao div 2) div ao))
      in
        comp (0, r);
        comp (1, g);
        comp (2, b);
        W8A.update (arr, off + 3, W8.fromInt ((ao + 127) div 255))
      end

  (* --- public single-pixel ops --- *)

  fun blank (w, h) color = Image.fill (w, h) color

  fun setPixel img p color =
    let val c = toCanvas img in put c p color; freeze c end

  fun blendPixel img p color =
    let val c = toCanvas img in blend c p color; freeze c end

  (* --- lines (Bresenham) --- *)

  (* The line is walked from its lexicographically smaller endpoint, so both
     directions set the same pixels. After k steps along the longer axis
     (length `major`) the offset along the shorter one (length `minor`) is
     k*minor/major rounded to nearest, halves down. That closed form lets the
     walk start at the first visible step, with the error term Bresenham's
     algorithm has there, and stop at the last. *)
  fun drawLine (c as { width, height, ... } : canvas) p q color =
    let
      val ((x0, y0), (x1, y1)) =
        if #1 q < #1 p orelse (#1 q = #1 p andalso #2 q < #2 p)
        then (q, p) else (p, q)
      val dx = x1 - x0
      val dy = L.abs (y1 - y0)
      val down = y0 <= y1
      val steep = dy > dx
      val major = L.max (dx, dy)
      val minor = L.min (dx, dy)
      (* Offsets from the start that stay on the canvas, per axis. *)
      val xs = (~x0, big width - 1 - x0)
      val ys = if down then (~y0, big height - 1 - y0)
               else (y0 - (big height - 1), y0)
      val ((majorLo, majorHi), (minorLo, minorHi)) =
        if steep then (ys, xs) else (xs, ys)
      (* The steps whose minor offset is within minorLo..minorHi. *)
      val (lo, hi) =
        if minor = 0 then
          if minorLo <= 0 andalso minorHi >= 0 then (0, major) else (1, 0)
        else
          (major * (2 * minorLo - 1) div (2 * minor) + 1,
           major * (2 * minorHi + 1) div (2 * minor))
      val first = L.max (0, L.max (majorLo, lo))
      val last  = L.min (major, L.min (majorHi, hi))
    in
      if first > last then ()
      else
        let
          val off = if minor = 0 then 0
                    else ~ ((major - 2 * first * minor) div (2 * major))
          val err = 2 * first * minor - major - 2 * major * off
          val sy = if down then 1 else ~1
          fun at (k, m) =
            if steep then (x0 + m, if down then y0 + k else y0 - k)
            else (x0 + k, if down then y0 + m else y0 - m)
          val (startX, startY) = at (first, off)
          fun loop (n, x, y, err) =
            (put c (x, y) color;
             if n = 0 then ()
             else
               let
                 val err' = err + 2 * minor
                 val turn = err' > 0
                 val err'' = if turn then err' - 2 * major else err'
               in
                 if steep
                 then loop (n - 1, if turn then x + 1 else x, y + sy, err'')
                 else loop (n - 1, x + 1, if turn then y + sy else y, err'')
               end)
        in
          loop (L.toInt (last - first), L.toInt startX, L.toInt startY, err)
        end
    end

  fun bigPt (x, y) = (big x, big y)

  fun line img { x0, y0, x1, y1 } color =
    let val c = toCanvas img
    in drawLine c (bigPt (x0, y0)) (bigPt (x1, y1)) color; freeze c end

  (* --- rectangles --- *)

  fun fillRect img { x, y, w, h } color =
    let
      val c = toCanvas img
      val (x0, y0) = bigPt (x, y)
    in
      eachWithin (#height c) (y0, y0 + big h - 1)
        (fn row => hspan c row (x0, x0 + big w - 1) color);
      freeze c
    end

  fun rect img { x, y, w, h } color =
    let
      val c = toCanvas img
      val (x0, y0) = bigPt (x, y)
      val x1 = x0 + big w - 1
      val y1 = y0 + big h - 1
    in if w <= 0 orelse h <= 0 then freeze c
       else
         (drawLine c (x0, y0) (x1, y0) color;             (* top *)
          drawLine c (x0, y1) (x1, y1) color;             (* bottom *)
          drawLine c (x0, y0) (x0, y1) color;             (* left *)
          drawLine c (x1, y0) (x1, y1) color;             (* right *)
          freeze c)
    end

  (* --- filled round shapes --- *)

  (* Fill a shape that is symmetric about the row and column of its center.
     `walk f` must call f (half, dy) for its boundary points: rows cy + dy and
     cy - dy are then covered from cx - half to cx + half. Only rows on the
     canvas are stored. *)
  fun fillSymmetric (c as { height, ... } : canvas) (cx, cy) walk color =
    let
      val halves = Array.array (height, ~1)
      fun note (y, half) =
        if y < 0 orelse y >= big height then ()
        else
          let val row = L.toInt y
          in if half > Array.sub (halves, row)
             then Array.update (halves, row, half) else ()
          end
      val () = walk (fn (half, dy) => (note (cy + big dy, half);
                                       note (cy - big dy, half)))
      fun rows y =
        if y >= height then ()
        else
          let val half = Array.sub (halves, y)
          in
            if half < 0 then () else hspan c y (cx - big half, cx + big half) color;
            rows (y + 1)
          end
    in rows 0 end

  (* Is any of the shape with this center and these radii on the canvas? *)
  fun roundVisible c (cx, cy) (rx, ry) =
    rx >= 0 andalso ry >= 0
    andalso meets c (cx - big rx, cy - big ry, cx + big rx, cy + big ry)

  (* --- circles (midpoint) --- *)

  (* Call f (x, y) for each boundary point with 0 <= x <= y. *)
  fun circlePoints r f =
    let
      fun loop (x, y, d) =
        if x > y then ()
        else
          (f (x, y);
           if d < 0 then loop (x + 1, y, d + 2 * big x + 3)
           else loop (x + 1, y - 1, d + 2 * (big x - big y) + 5))
    in loop (0, r, 1 - big r) end

  (* All eight reflections of a first-octant offset. *)
  fun octants f (x, y) =
    (f (x, y); f (~x, y); f (x, ~y); f (~x, ~y);
     f (y, x); f (~y, x); f (y, ~x); f (~y, ~x))

  fun circle img { cx, cy, r } color =
    let
      val c = toCanvas img
      val center as (bx, by) = bigPt (cx, cy)
      fun plot (x, y) = putL c (bx + big x, by + big y) color
    in
      if roundVisible c center (r, r) then circlePoints r (octants plot) else ();
      freeze c
    end

  fun fillCircle img { cx, cy, r } color =
    let
      val c = toCanvas img
      val center = bigPt (cx, cy)
      fun walk f = circlePoints r (fn (x, y) => (f (x, y); f (y, x)))
    in
      if roundVisible c center (r, r)
      then fillSymmetric c center walk color else ();
      freeze c
    end

  (* --- ellipses (midpoint) --- *)

  (* Walk the first-quadrant boundary of an ellipse with radii (rx, ry) >= 0,
     invoking [f (x, y)] for each boundary point with x, y >= 0.  Standard
     two-region midpoint ellipse.  The slope trackers dx/dy and the decision
     variables d1/d2 (scaled by 4 to absorb the usual fractions) are exact
     LargeInt values, so the visited pixel set is identical across compilers
     at any radius. *)
  fun ellipsePoints (rx, ry) f =
    let
      val rx2 = big rx * big rx
      val ry2 = big ry * big ry
      fun region1 (x, y, dx, dy, d1) =
        if dx >= dy then (x, y, dx, dy)
        else
          (f (x, y);
           let val dx' = dx + 2 * ry2
           in
             if d1 < 0 then region1 (x + 1, y, dx', dy, d1 + 4 * (dx' + ry2))
             else
               let val dy' = dy - 2 * rx2
               in region1 (x + 1, y - 1, dx', dy', d1 + 4 * (dx' - dy' + ry2)) end
           end)
      (* Returns the first x beyond those already visited on the axis row. *)
      fun region2 (x, y, dx, dy, d2) =
        if y < 0 then x
        else
          (f (x, y);
           let val dy' = dy - 2 * rx2
           in
             if d2 > 0 then region2 (x, y - 1, dx, dy', d2 + 4 * (rx2 - dy'))
             else
               let val dx' = dx + 2 * ry2
               in region2 (x + 1, y - 1, dx', dy', d2 + 4 * (dx' - dy' + rx2)) end
           end)
      val (x1, y1, dx1, dy1) =
        region1 (0, ry, 0, 2 * rx2 * big ry, 4 * ry2 - 4 * rx2 * big ry + rx2)
      val odd = 2 * big x1 + 1
      val below = big y1 - 1
      val d2 = ry2 * odd * odd + 4 * rx2 * below * below - 4 * rx2 * ry2
      (* Region 2 takes one step per row, so a flat ellipse reaches the axis
         row before x reaches rx; the rest of its tip lies on that row. *)
      fun tip x = if x > rx then ()
                  else (f (x, 0); if x = rx then () else tip (x + 1))
    in
      tip (region2 (x1, y1, dx1, dy1, d2))
    end

  fun ellipse img { cx, cy, rx, ry } color =
    let
      val c = toCanvas img
      val center as (bx, by) = bigPt (cx, cy)
      fun put4 (x, y) =
        (putL c (bx + big x, by + big y) color; putL c (bx - big x, by + big y) color;
         putL c (bx + big x, by - big y) color; putL c (bx - big x, by - big y) color)
    in
      if roundVisible c center (rx, ry) then ellipsePoints (rx, ry) put4 else ();
      freeze c
    end

  fun fillEllipse img { cx, cy, rx, ry } color =
    let
      val c = toCanvas img
      val center = bigPt (cx, cy)
    in
      if roundVisible c center (rx, ry)
      then fillSymmetric c center (ellipsePoints (rx, ry)) color else ();
      freeze c
    end

  (* --- circular arc --- *)

  (* Reuses the midpoint-circle point set so that a full-turn arc draws the
     exact same pixels as [circle]; each candidate point is kept only when its
     angle falls within the requested counter-clockwise sweep. *)
  fun arc img { cx, cy, r, startAngle, endAngle } color =
    let
      val c = toCanvas img
      val twoPi = 2.0 * Math.pi
      val span = endAngle - startAngle
      fun norm x = x - twoPi * Real.realFloor (x / twoPi)
      val center as (bx, by) = bigPt (cx, cy)
      fun inArc (x, y) =
        let val a = Math.atan2 (Real.fromInt y, Real.fromInt x)
        in norm (a - startAngle) <= span end
      fun plot (x, y) =
        if inArc (x, y) then putL c (bx + big x, by + big y) color else ()
    in
      if roundVisible c center (r, r) then circlePoints r (octants plot) else ();
      freeze c
    end

  (* --- polylines --- *)

  fun polyline img pts color =
    let
      val c = toCanvas img
      fun loop (p :: q :: rest) =
            (drawLine c (bigPt p) (bigPt q) color; loop (q :: rest))
        | loop [p] = put c p color  (* single point *)
        | loop [] = ()
    in loop pts; freeze c end

  (* --- scanline fill for polygons (even-odd) --- *)

  (* Crossings are (floor x, ceiling x) pairs, sorted left to right. *)
  fun insertAsc (p : L.int * L.int, []) = [p]
    | insertAsc (p, q :: qs) =
        if #1 p < #1 q orelse (#1 p = #1 q andalso #2 p <= #2 q)
        then p :: q :: qs else q :: insertAsc (p, qs)
  fun sortAsc xs = foldl insertAsc [] xs

  (* The fill is the polygon's outline plus every pixel whose center is inside
     it (even-odd rule), as for the filled circle and ellipse. *)
  fun fillPolygonInto (c as { height, ... } : canvas) pts color =
    case map bigPt pts of
      [] => ()
    | [_] => ()
    | pts as (_, firstY) :: others =>
      let
        val ymin = foldl (fn ((_, y), m) => L.min (y, m)) firstY others
        val ymax = foldl (fn ((_, y), m) => L.max (y, m)) firstY others
        (* edges as adjacent vertex pairs, wrapping last->first *)
        val edges = ListPair.zip (pts, others @ [hd pts])
        fun scan row =
          let
            val y = big row
            (* half-open rule: an edge owns its top end but not its bottom end,
               so a vertex shared by two edges is counted consistently *)
            fun crossing (((x0, y0), (x1, y1)), acc) =
              if y0 = y1 orelse y < L.min (y0, y1) orelse y >= L.max (y0, y1)
              then acc
              else
                let
                  val num = (x1 - x0) * (y - y0)
                  val den = y1 - y0
                in (x0 + num div den, x0 - (~num) div den) :: acc end
            fun spans (a :: b :: rest) =
                  (hspan c row (#2 a, #1 b) color; spans rest)
              | spans _ = ()
          in spans (sortAsc (foldl crossing [] edges)) end
      in
        eachWithin height (ymin, ymax) scan;
        app (fn (p, q) => drawLine c p q color) edges
      end

  fun fillPolygon img pts color =
    let val c = toCanvas img in fillPolygonInto c pts color; freeze c end

  (* --- triangles --- *)

  fun triangle img (a, b, cc) color =
    let
      val c = toCanvas img
    in
      drawLine c (bigPt a) (bigPt b) color;
      drawLine c (bigPt b) (bigPt cc) color;
      drawLine c (bigPt cc) (bigPt a) color;
      freeze c
    end

  fun fillTriangle img (a, b, cc) color =
    let val c = toCanvas img
    in fillPolygonInto c [a, b, cc] color; freeze c end

  (* --- blit --- *)

  fun blit img { dst, src } =
    let
      val c = toCanvas img
      val () = checkImage src
      val (dx, dy) = dst
      (* The canvas columns or rows that a source of the given size covers
         from the given offset. *)
      fun covered (size, offset, srcSize) =
        eachWithin size (big offset, big offset + big srcSize - 1)
    in
      covered (#height c, dy, #height src)
        (fn y =>
           covered (#width c, dx, #width src)
             (fn x => put c (x, y) (Image.getPixel src (x - dx, y - dy))));
      freeze c
    end
end
