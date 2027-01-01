(* raster.sml

   Implementation of RASTER: a small 2D rasterizer over the sml-image RGBA8
   representation.

   Strategy: all drawing happens on a `canvas`, a mutable Word8Array copy of
   an image's bytes.  `withCanvas` makes one, lets the caller draw any number
   of shapes, and freezes it back into a new immutable `image`; every pure
   function is `withCanvas` around a single shape, which keeps the public API
   purely functional while drawing a shape is O(pixels) rather than allocating
   a whole new vector per pixel.

   Shapes are cut down to the clip rectangle before any pixel is visited, and
   geometry that can exceed a fixed-width `int` (MLton's default has 32 bits)
   is done in LargeInt, so neither the size nor the position of a shape can
   raise. *)

structure Raster :> RASTER =
struct
  type image = Image.image
  type rgba8 = Image.rgba8

  datatype mode = Src | Over
  datatype fillRule = EvenOdd | NonZero
  datatype cap  = ButtCap | RoundCap | SquareCap
  datatype join = MiterJoin | RoundJoin | BevelJoin

  structure W8  = Word8
  structure W8V = Word8Vector
  structure W8A = Word8Array
  structure L   = LargeInt

  val big = L.fromInt

  (* --- the canvas: array of 4*w*h bytes, RGBA row-major, plus settings ---

     clip   (x0, y0, x1, y1): columns x0..x1-1 and rows y0..y1-1 may change.
     gen    number of the shape being drawn.
     stamp  per pixel, the number of the last shape that wrote it; this is how
            `Over` writes each pixel once per shape.  Empty until needed.
     cov    per pixel, the coverage collected for the current anti-aliased
            outline; `touched` lists the pixels that have any.  Empty until
            needed. *)
  type canvas =
    { width : int, height : int, arr : W8A.array,
      mode : mode ref,
      clip : (int * int * int * int) ref,
      gen : int ref,
      stamp : int Array.array ref,
      cov : W8A.array ref,
      touched : int list ref }

  (* `image` is a public record, so its fields may disagree. *)
  fun checkImage ({ width, height, data } : image) =
    if width < 0 orelse height < 0
    then raise Image.Image "negative dimension"
    else if big (W8V.length data) <> 4 * big width * big height
    then raise Image.Image "data length does not match width*height*4"
    else ()

  fun toCanvas (img as { width, height, data } : image) : canvas =
    (checkImage img;
     let val arr = W8A.array (W8V.length data, 0w0)
     in
       W8A.copyVec { src = data, dst = arr, di = 0 };
       { width = width, height = height, arr = arr,
         mode = ref Src,
         clip = ref (0, 0, width, height),
         gen = ref 0,
         stamp = ref (Array.fromList []),
         cov = ref (W8A.fromList []),
         touched = ref [] }
     end)

  fun freeze ({ width, height, arr, ... } : canvas) : image =
    { width = width, height = height, data = W8A.vector arr }

  fun inClip ({ clip, ... } : canvas) (x, y) =
    let val (x0, y0, x1, y1) = !clip
    in x >= x0 andalso y >= y0 andalso x < x1 andalso y < y1 end

  fun inClipL ({ clip, ... } : canvas) (x, y) =
    let val (x0, y0, x1, y1) = !clip
    in x >= big x0 andalso y >= big y0 andalso x < big x1 andalso y < big y1 end

  (* Overwrite the pixel at byte offset `off`. *)
  fun storeAt (arr, off) ({ r, g, b, a } : rgba8) =
    (W8A.update (arr, off,     r);
     W8A.update (arr, off + 1, g);
     W8A.update (arr, off + 2, b);
     W8A.update (arr, off + 3, a))

  (* Source-over blend of one straight-alpha pixel onto the pixel at byte
     offset `off`. With ao = 255 * (result alpha), each channel is the average
     of source and destination weighted by their shares of ao, rounded to
     nearest. Over an opaque destination that is
     (src*a + dst*(255-a) + 127) div 255. *)
  fun blendAt (arr, off) ({ r, g, b, a } : rgba8) =
    if a = 0w0 then ()
    else
      let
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

  (* Opaque write of one pixel, clipped, whatever the mode. *)
  fun store (c as { width, arr, ... } : canvas) (x, y) color =
    if inClip c (x, y) then storeAt (arr, 4 * (y * width + x)) color else ()

  (* Blend of one pixel, clipped, whatever the mode. *)
  fun blend (c as { width, arr, ... } : canvas) (x, y) color =
    if inClip c (x, y) then blendAt (arr, 4 * (y * width + x)) color else ()

  (* One pixel of the shape being drawn, clipped: overwritten in `Src` mode,
     blended in `Over` mode unless this shape has already written it. *)
  fun put (c as { width, arr, mode, stamp, gen, ... } : canvas) (x, y) color =
    if inClip c (x, y) then
      let val i = y * width + x
      in
        case !mode of
          Src => storeAt (arr, 4 * i) color
        | Over =>
            let val s = !stamp
            in
              if Array.sub (s, i) = !gen then ()
              else (Array.update (s, i, !gen); blendAt (arr, 4 * i) color)
            end
      end
    else ()

  (* As put, at LargeInt coordinates. *)
  fun putL c (x, y) color =
    if inClipL c (x, y) then put c (L.toInt x, L.toInt y) color else ()

  fun needStamps ({ width, height, stamp, ... } : canvas) =
    if Array.length (!stamp) = width * height then ()
    else stamp := Array.array (width * height, 0)

  (* Start a new shape: pixels written from here on count as unwritten. *)
  fun nextGen ({ gen, stamp, ... } : canvas) =
    if !gen >= 1000000000
    then (Array.modify (fn _ => 0) (!stamp); gen := 1)
    else gen := !gen + 1

  fun beginShape (c as { mode, ... } : canvas) =
    ((case !mode of Src => () | Over => needStamps c); nextGen c)

  (* The color with its alpha scaled by a coverage of 0..255. *)
  fun scaled ({ r, g, b, a } : rgba8) coverage : rgba8 =
    { r = r, g = g, b = b,
      a = W8.fromInt ((W8.toInt a * coverage + 127) div 255) }

  (* Does the box with corners (x0, y0) and (x1, y1), inclusive, meet the
     clip? *)
  fun meets ({ clip, ... } : canvas) (x0, y0, x1, y1) =
    let val (cx0, cy0, cx1, cy1) = !clip
    in x0 < big cx1 andalso y0 < big cy1 andalso x1 >= big cx0 andalso y1 >= big cy0 end

  (* Apply f to each int in lo..hi that is also in first..beyond-1. *)
  fun eachIn (first, beyond) (lo, hi) f =
    let
      val first = L.max (lo, big first)
      val last  = L.min (hi, big beyond - 1)
    in
      if first > last then ()
      else
        let
          val last = L.toInt last
          fun go i = if i > last then () else (f i; go (i + 1))
        in go (L.toInt first) end
    end

  (* Apply f to each clip row in lo..hi, or each clip column. *)
  fun eachRow ({ clip, ... } : canvas) range f =
    let val (_, y0, _, y1) = !clip in eachIn (y0, y1) range f end
  fun eachCol ({ clip, ... } : canvas) range f =
    let val (x0, _, x1, _) = !clip in eachIn (x0, x1) range f end

  (* Columns x0..x1 (inclusive, clipped) of canvas row y. *)
  fun hspan c y (x0, x1) color =
    eachCol c (x0, x1) (fn x => put c (x, y) color)

  (* --- lines (Bresenham) --- *)

  (* The line is walked from its lexicographically smaller endpoint, so both
     directions set the same pixels. After k steps along the longer axis
     (length `major`) the offset along the shorter one (length `minor`) is
     k*minor/major rounded to nearest, halves down. That closed form lets the
     walk start at the first visible step, with the error term Bresenham's
     algorithm has there, and stop at the last. *)
  fun drawLine (c as { clip, ... } : canvas) p q color =
    let
      val (cx0, cy0, cx1, cy1) = !clip
      val ((x0, y0), (x1, y1)) =
        if #1 q < #1 p orelse (#1 q = #1 p andalso #2 q < #2 p)
        then (q, p) else (p, q)
      val dx = x1 - x0
      val dy = L.abs (y1 - y0)
      val down = y0 <= y1
      val steep = dy > dx
      val major = L.max (dx, dy)
      val minor = L.min (dx, dy)
      (* Offsets from the start that stay inside the clip, per axis. *)
      val xs = (big cx0 - x0, big cx1 - 1 - x0)
      val ys = if down then (big cy0 - y0, big cy1 - 1 - y0)
               else (y0 - (big cy1 - 1), y0 - big cy0)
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

  fun lineInto c { x0, y0, x1, y1 } color =
    drawLine c (bigPt (x0, y0)) (bigPt (x1, y1)) color

  (* --- rectangles --- *)

  fun fillRectInto c { x, y, w, h } color =
    let val (x0, y0) = bigPt (x, y)
    in
      eachRow c (y0, y0 + big h - 1)
        (fn row => hspan c row (x0, x0 + big w - 1) color)
    end

  fun rectInto c { x, y, w, h } color =
    let
      val (x0, y0) = bigPt (x, y)
      val x1 = x0 + big w - 1
      val y1 = y0 + big h - 1
    in if w <= 0 orelse h <= 0 then ()
       else
         (drawLine c (x0, y0) (x1, y0) color;             (* top *)
          drawLine c (x0, y1) (x1, y1) color;             (* bottom *)
          drawLine c (x0, y0) (x0, y1) color;             (* left *)
          drawLine c (x1, y0) (x1, y1) color)             (* right *)
    end

  (* --- filled round shapes --- *)

  (* Visit the rows of a shape that is symmetric about the row and column of
     its center. `walk f` must call f (half, dy) for its boundary points: rows
     cy + dy and cy - dy then reach from cx - half to cx + half, and `row` is
     called once with (y, half) for each such row on the canvas. Only rows on
     the canvas are stored. *)
  fun symmetricRows ({ height, ... } : canvas) cy walk row =
    let
      val halves = Array.array (height, ~1)
      fun note (y, half) =
        if y < 0 orelse y >= big height then ()
        else
          let val r = L.toInt y
          in if half > Array.sub (halves, r)
             then Array.update (halves, r, half) else ()
          end
      val () = walk (fn (half, dy) => (note (cy + big dy, half);
                                       note (cy - big dy, half)))
      fun rows y =
        if y >= height then ()
        else
          let val half = Array.sub (halves, y)
          in
            if half < 0 then () else row (y, half);
            rows (y + 1)
          end
    in rows 0 end

  (* Fill such a shape. *)
  fun fillSymmetric c (cx, cy) walk color =
    symmetricRows c cy walk
      (fn (y, half) => hspan c y (cx - big half, cx + big half) color)

  (* Is any of the shape with this center and these radii inside the clip? *)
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

  (* The boundary of the disk as (half, dy) pairs, for symmetricRows. *)
  fun diskWalk r f = circlePoints r (fn (x, y) => (f (x, y); f (y, x)))

  fun circleInto c { cx, cy, r } color =
    let
      val center as (bx, by) = bigPt (cx, cy)
      fun plot (x, y) = putL c (bx + big x, by + big y) color
    in
      if roundVisible c center (r, r) then circlePoints r (octants plot) else ()
    end

  fun fillCircleInto c { cx, cy, r } color =
    let val center = bigPt (cx, cy)
    in
      if roundVisible c center (r, r)
      then fillSymmetric c center (diskWalk r) color else ()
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

  (* All four reflections of a first-quadrant offset. *)
  fun quadrants f (x, y) = (f (x, y); f (~x, y); f (x, ~y); f (~x, ~y))

  fun ellipseInto c { cx, cy, rx, ry } color =
    let
      val center as (bx, by) = bigPt (cx, cy)
      fun put4 (x, y) =
        (putL c (bx + big x, by + big y) color; putL c (bx - big x, by + big y) color;
         putL c (bx + big x, by - big y) color; putL c (bx - big x, by - big y) color)
    in
      if roundVisible c center (rx, ry) then ellipsePoints (rx, ry) put4 else ()
    end

  fun fillEllipseInto c { cx, cy, rx, ry } color =
    let val center = bigPt (cx, cy)
    in
      if roundVisible c center (rx, ry)
      then fillSymmetric c center (ellipsePoints (rx, ry)) color else ()
    end

  (* --- arcs, sectors and segments --- *)

  val twoPi = 2.0 * Math.pi

  (* Is the direction of angle `a` within the sweep?  Both ends count; the
     end angle is not wrapped, so a sweep that runs backwards is empty. *)
  fun inSweep (startAngle, endAngle) =
    let
      val span = endAngle - startAngle
      fun norm x = x - twoPi * Real.realFloor (x / twoPi)
    in fn a => norm (a - startAngle) <= span end

  (* Reuses the midpoint-circle point set so that a full-turn arc draws the
     exact same pixels as [circle]; each candidate point is kept only when its
     angle falls within the requested sweep. *)
  fun arcInto c { cx, cy, r, startAngle, endAngle } color =
    let
      val within = inSweep (startAngle, endAngle)
      val center as (bx, by) = bigPt (cx, cy)
      fun inArc (x, y) = within (Math.atan2 (Real.fromInt y, Real.fromInt x))
      fun plot (x, y) =
        if inArc (x, y) then putL c (bx + big x, by + big y) color else ()
    in
      if roundVisible c center (r, r) then circlePoints r (octants plot) else ()
    end

  (* As arcInto over the midpoint ellipse; the angle of a point is that of
     the point of the unit circle it is stretched from. *)
  fun ellipseArcInto c { cx, cy, rx, ry, startAngle, endAngle } color =
    let
      val within = inSweep (startAngle, endAngle)
      val center as (bx, by) = bigPt (cx, cy)
      val (sx, sy) = if rx > 0 andalso ry > 0
                     then (Real.fromInt ry, Real.fromInt rx) else (1.0, 1.0)
      fun plot (x, y) =
        if within (Math.atan2 (Real.fromInt y * sy, Real.fromInt x * sx))
        then putL c (bx + big x, by + big y) color else ()
    in
      if roundVisible c center (rx, ry)
      then ellipsePoints (rx, ry) (quadrants plot) else ()
    end

  (* The pixels of the disk that `keep (dx, dy)` accepts, dx and dy being
     real offsets from the center. *)
  fun diskWhere c { cx, cy, r } keep color =
    let val center as (bx, by) = bigPt (cx, cy)
    in
      if roundVisible c center (r, r) then
        symmetricRows c by (diskWalk r)
          (fn (y, half) =>
             let val dy = Real.fromLargeInt (big y - by)
             in
               eachCol c (bx - big half, bx + big half)
                 (fn x => if keep (Real.fromLargeInt (big x - bx), dy)
                          then put c (x, y) color else ())
             end)
      else ()
    end

  fun pieSliceInto c { cx, cy, r, startAngle, endAngle } color =
    let
      val within = inSweep (startAngle, endAngle)
      val any = endAngle - startAngle >= 0.0
      (* the center has no direction; it belongs to every slice *)
      fun keep (dx, dy) =
        if Real.== (dx, 0.0) andalso Real.== (dy, 0.0) then any
        else within (Math.atan2 (dy, dx))
    in diskWhere c { cx = cx, cy = cy, r = r } keep color end

  (* The chord is the line at distance r * cos (span / 2) from the center,
     square to the direction of the middle of the sweep; the segment is the
     part of the disk on its far side. *)
  fun chordInto c (a as { cx, cy, r, startAngle, endAngle }) color =
    let
      val span = endAngle - startAngle
      val radius = Real.fromInt r
    in
      if span >= twoPi then fillCircleInto c { cx = cx, cy = cy, r = r } color
      else if span >= 0.0 then
        let
          val middle = startAngle + span / 2.0
          val (mx, my) = (Math.cos middle, Math.sin middle)
          val limit = radius * Math.cos (span / 2.0) - 1E~9 * (radius + 1.0)
        in
          diskWhere c { cx = cx, cy = cy, r = r }
            (fn (dx, dy) => dx * mx + dy * my >= limit) color;
          arcInto c a color
        end
      else ()
    end

  (* --- polylines and polygon outlines --- *)

  fun polylineInto c pts color =
    let
      fun loop (p :: q :: rest) =
            (drawLine c (bigPt p) (bigPt q) color; loop (q :: rest))
        | loop [p] = put c p color  (* single point *)
        | loop [] = ()
    in loop pts end

  fun polygonInto c pts color =
    case pts of
      [] => ()
    | [p] => put c p color
    | first :: _ =>
        let
          fun loop (p :: (rest as q :: _)) =
                (drawLine c (bigPt p) (bigPt q) color; loop rest)
            | loop [p] = drawLine c (bigPt p) (bigPt first) color
            | loop [] = ()
        in loop pts end

  (* --- scanline fill for polygons (even-odd) --- *)

  (* Crossings are (floor x, ceiling x) pairs, sorted left to right. *)
  fun insertAsc (p : L.int * L.int, []) = [p]
    | insertAsc (p, q :: qs) =
        if #1 p < #1 q orelse (#1 p = #1 q andalso #2 p <= #2 q)
        then p :: q :: qs else q :: insertAsc (p, qs)
  fun sortAsc xs = foldl insertAsc [] xs

  (* The fill is the polygon's outline plus every pixel whose center is inside
     it (even-odd rule), as for the filled circle and ellipse. *)
  fun fillPolygonInto c pts color =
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
        eachRow c (ymin, ymax) scan;
        app (fn (p, q) => drawLine c p q color) edges
      end

  (* --- triangles --- *)

  fun triangleInto c (a, b, cc) color =
    (drawLine c (bigPt a) (bigPt b) color;
     drawLine c (bigPt b) (bigPt cc) color;
     drawLine c (bigPt cc) (bigPt a) color)

  fun fillTriangleInto c (a, b, cc) color = fillPolygonInto c [a, b, cc] color

  (* --- rounded rectangles --- *)

  (* The corner radius that fits, and the rectangle (xl, yt)-(xr, yb) on which
     the corner centers lie; NONE when there is nothing to draw. *)
  fun roundGeometry c { x, y, w, h, radius } =
    if w <= 0 orelse h <= 0
       orelse not (meets c (big x, big y, big x + big w - 1, big y + big h - 1))
    then NONE
    else
      let val r = Int.max (0, Int.min (radius, Int.min ((w - 1) div 2, (h - 1) div 2)))
      in SOME (r, big x + big r, big y + big r,
               big x + big w - 1 - big r, big y + big h - 1 - big r)
      end

  fun roundRectInto c rr color =
    case roundGeometry c rr of
      NONE => ()
    | SOME (r, xl, yt, xr, yb) =>
        let
          val br = big r
          (* each quarter of the circle goes to its own corner *)
          fun plot (ox, oy) =
            putL c ((if ox < 0 then xl else xr) + big ox,
                    (if oy < 0 then yt else yb) + big oy) color
        in
          circlePoints r (octants plot);
          drawLine c (xl, yt - br) (xr, yt - br) color;   (* top *)
          drawLine c (xl, yb + br) (xr, yb + br) color;   (* bottom *)
          drawLine c (xl - br, yt) (xl - br, yb) color;   (* left *)
          drawLine c (xr + br, yt) (xr + br, yb) color    (* right *)
        end

  fun fillRoundRectInto (c as { height, ... } : canvas) rr color =
    case roundGeometry c rr of
      NONE => ()
    | SOME (r, xl, yt, xr, yb) =>
        let
          val br = big r
          (* how far each canvas row of the two rounded ends reaches beyond
             the corner centers *)
          val halves = Array.array (height, ~1)
          fun note (y, half) =
            if y < 0 orelse y >= big height then ()
            else
              let val row = L.toInt y
              in if half > Array.sub (halves, row)
                 then Array.update (halves, row, half) else ()
              end
          val () = diskWalk r (fn (half, dy) => (note (yb + big dy, half);
                                                 note (yt - big dy, half)))
          fun ends y =
            if y >= height then ()
            else
              let val half = Array.sub (halves, y)
              in
                if half < 0 then ()
                else hspan c y (xl - big half, xr + big half) color;
                ends (y + 1)
              end
        in
          ends 0;
          eachRow c (yt, yb) (fn row => hspan c row (xl - br, xr + br) color)
        end

  (* --- blit and crop --- *)

  (* Copy or blend the part `srcRect` of `src` to `dst`, clipped. *)
  fun blitInto over (c as { width, arr, clip, ... } : canvas)
               { dst = (dx, dy), src : image, srcRect = { x = sx, y = sy, w, h } } =
    let
      val () = checkImage src
      val (cx0, cy0, cx1, cy1) = !clip
      val srcW = #width src
      (* The canvas positions lo..hi along one axis that receive a source
         pixel: the rectangle cut down to the source, moved, then clipped. *)
      fun range (d, s, n, srcSize, c0, c1) =
        let
          val shift = big d - big s        (* canvas position - source position *)
          val lo = L.max (L.max (big s, 0) + shift, big c0)
          val hi = L.min (L.min (big s + big n, big srcSize) + shift, big c1) - 1
        in (lo, hi, shift) end
      val (xlo, xhi, xshift) = range (dx, sx, w, srcW, cx0, cx1)
      val (ylo, yhi, yshift) = range (dy, sy, h, #height src, cy0, cy1)
    in
      if xlo > xhi orelse ylo > yhi then ()
      else
        let
          val x0 = L.toInt xlo
          val n = L.toInt (xhi - xlo) + 1
          val srcX = L.toInt (xlo - xshift)
          fun row y =
            let
              val srcOff = 4 * (L.toInt (big y - yshift) * srcW + srcX)
              val dstOff = 4 * (y * width + x0)
            in
              if over then
                let
                  fun px i =
                    if i >= n then ()
                    else
                      (blendAt (arr, dstOff + 4 * i)
                         { r = W8V.sub (#data src, srcOff + 4 * i),
                           g = W8V.sub (#data src, srcOff + 4 * i + 1),
                           b = W8V.sub (#data src, srcOff + 4 * i + 2),
                           a = W8V.sub (#data src, srcOff + 4 * i + 3) };
                       px (i + 1))
                in px 0 end
              else
                Word8ArraySlice.copyVec
                  { src = Word8VectorSlice.slice (#data src, srcOff, SOME (4 * n)),
                    dst = arr, di = dstOff }
            end
          fun rows y = if y > L.toInt yhi then () else (row y; rows (y + 1))
        in rows (L.toInt ylo) end
    end

  fun whole ({ dst, src } : { dst : int * int, src : image }) =
    { dst = dst, src = src,
      srcRect = { x = 0, y = 0, w = #width src, h = #height src } }

  fun crop (img : image) { x, y, w, h } : image =
    let
      val () = checkImage img
      val x0 = L.max (big x, 0)
      val y0 = L.max (big y, 0)
      val x1 = L.min (big x + big w, big (#width img))
      val y1 = L.min (big y + big h, big (#height img))
    in
      if x0 >= x1 orelse y0 >= y1
      then { width = 0, height = 0, data = W8V.fromList [] }
      else
        let
          val (x0, y0) = (L.toInt x0, L.toInt y0)
          val (nw, nh) = (L.toInt x1 - x0, L.toInt y1 - y0)
          val rowBytes = 4 * nw
        in
          { width = nw, height = nh,
            data = W8V.tabulate (rowBytes * nh, fn i =>
              W8V.sub (#data img,
                       4 * ((y0 + i div rowBytes) * #width img + x0) + i mod rowBytes)) }
        end
    end

  (* --- path fill --- *)

  (* Path coordinates are 24.8 fixed point: 256 units to the pixel. *)

  fun ceilDiv (a : L.int, b) = ~ ((~ a) div b)      (* b > 0 *)

  fun toFixed (v : real) : L.int option =
    if Real.isFinite v
    then SOME (Real.toLargeInt IEEEReal.TO_NEAREST
                 (256.0 * Real.max (~1073741824.0, Real.min (1073741824.0, v))))
    else NONE

  (* An edge runs down from (xa, ya) to (xb, yb), ya < yb; dir is 1 when the
     contour follows it downwards and ~1 when upwards. *)
  type edge = { xa : L.int, ya : L.int, xb : L.int, yb : L.int, dir : int }

  (* A level edge at height y from x0 to x1, x0 < x1.  Level edges enclose
     nothing by themselves, so the fills ignore them, but the anti-aliased
     fill needs to know which pixels they pass through. *)
  type flat = { y : L.int, x0 : L.int, x1 : L.int }

  fun addEdge (((x0, y0), (x1, y1)), acc as (edges : edge list, flats : flat list)) =
    if y0 = y1 then
      if x0 = x1 then acc
      else (edges, { y = y0, x0 = L.min (x0, x1), x1 = L.max (x0, x1) } :: flats)
    else if y0 < y1
    then ({ xa = x0, ya = y0, xb = x1, yb = y1, dir = 1 } :: edges, flats)
    else ({ xa = x1, ya = y1, xb = x0, yb = y0, dir = ~1 } :: edges, flats)

  (* The edges of one closed contour, added to acc. *)
  fun contourEdges (pts : (real * real) list, acc) =
    let
      fun fixed ([], out) = SOME (rev out)
        | fixed ((x, y) :: rest, out) =
            (case (toFixed x, toFixed y) of
               (SOME fx, SOME fy) => fixed (rest, (fx, fy) :: out)
             | _ => NONE)
    in
      case fixed (pts, []) of
        NONE => acc
      | SOME [] => acc
      | SOME (all as first :: _) =>
          let
            fun go (p :: (rest as q :: _), acc) = go (rest, addEdge ((p, q), acc))
              | go ([p], acc) = addEdge ((p, first), acc)
              | go ([], acc) = acc
          in go (all, acc) end
    end

  (* Call `row (y, active)` for each clip row that some edge is active on,
     top to bottom; an edge is active from `firstRow` to `lastRow`.  Edges
     wait in a table indexed by their first row and join the active list
     there. *)
  fun scanEdges ({ clip, ... } : canvas) (edges : edge list, firstRow, lastRow) row =
    let
      val (_, cy0, _, cy1) = !clip
    in
      if cy1 <= cy0 then ()
      else
        let
          val table = Array.array (cy1 - cy0, [] : (int * edge) list)
          fun enter e =
            let
              val first = L.max (firstRow e, big cy0)
              val last = L.min (lastRow e, big cy1 - 1)
            in
              if first > last then ()
              else
                let val i = L.toInt first - cy0
                in Array.update (table, i, (L.toInt last, e) :: Array.sub (table, i)) end
            end
          val () = app enter edges
          fun rows (y, active) =
            if y >= cy1 then ()
            else
              let
                val active = List.filter (fn (last, _) => last >= y) active
                             @ Array.sub (table, y - cy0)
              in
                if null active then () else row (y, active);
                rows (y + 1, active)
              end
        in rows (cy0, []) end
    end

  (* Merge sort; `le (a, b)` says that a may come before b. *)
  fun sortBy le xs =
    let
      fun merge ([], ys) = ys
        | merge (xs, []) = xs
        | merge (xs as x :: xt, ys as y :: yt) =
            if le (x, y) then x :: merge (xt, ys) else y :: merge (xs, yt)
      fun split ([], a, b) = (a, b)
        | split (x :: rest, a, b) = split (rest, x :: b, a)
      fun sort [] = []
        | sort [x] = [x]
        | sort xs = let val (a, b) = split (xs, [], []) in merge (sort a, sort b) end
    in sort xs end

  (* (column, direction) pairs by column. *)
  fun sortCrossings (xs : (int * int) list) = sortBy (fn ((a, _), (b, _)) => a <= b) xs

  fun inside EvenOdd winding = winding mod 2 <> 0
    | inside NonZero winding = winding <> 0

  (* Pixel centers: row y is sampled at y + 1/2, and a crossing at x claims
     the columns whose centers are at x or to its right. *)
  fun fillPathSharp (c as { clip, ... } : canvas) rule edges color =
    let
      val (cx0, _, cx1, _) = !clip
      fun clampCol v = L.toInt (L.max (big cx0, L.min (big cx1, v)))
      fun row (y, active) =
        let
          val sample = 256 * big y + 128
          fun crossing (_, { xa, ya, xb, yb, dir } : edge) =
            let val den = yb - ya
            in (clampCol (ceilDiv (xa * den + (sample - ya) * (xb - xa) - 128 * den,
                                   256 * den)), dir)
            end
          fun span (x, last) =
            if x > last then () else (put c (x, y) color; span (x + 1, last))
          fun sweep ((x, dir) :: (rest as (next, _) :: _), winding) =
                let val winding = winding + dir
                in
                  if inside rule winding then span (x, next - 1) else ();
                  sweep (rest, winding)
                end
            | sweep _ = ()
        in sweep (sortCrossings (map crossing active), 0) end
    in
      scanEdges c (edges,
                   fn (e : edge) => ceilDiv (#ya e - 128, 256),
                   fn (e : edge) => ceilDiv (#yb e - 128, 256) - 1) row
    end

  (* Where an edge is at height y, rounded to nearest, so that mirrored paths
     get mirrored coverage. *)
  fun edgeX ({ xa, ya, xb, yb, ... } : edge) y =
    if y <= ya then xa else if y >= yb then xb
    else xa + (2 * (y - ya) * (xb - xa) + (yb - ya)) div (2 * (yb - ya))

  (* Coverage of each pixel by the filled area.

     First pass, exact: for each pixel row the edges are cut into the pieces
     that lie in one pixel each; a piece adds its height to the pixel's
     `cover` and (height * twice its mean distance from the pixel's left side)
     to its `area`.  Summing cover from the left gives, for each pixel, the
     winding number averaged over the pixel in units of 1/131072.  The sums
     are whole numbers held in reals, which are exact here.

     That average is the covered area whenever at most one piece of edge
     (level edges included) lies in the pixel: the pixel then holds only two
     winding numbers one apart, and for both rules the rule applied to their
     average is the average of the rule.  `pieces` counts the pieces.

     Second pass, for the pixels with two or more pieces, where edges cross,
     meet at a corner or lie on top of each other and the average may count
     an overlap twice: the row is cut into at least 16 level strips, at every
     corner height as well, so that each edge crosses a strip from top to
     bottom, and a strip in which two edges cross is halved until they no
     longer do (or it is 1/256 pixel high).  The edges of a strip then keep
     one order from left to right, and the winding rule says, as in the sharp
     fill, which of them have the inside on one side only; those are the
     outline of the filled area within the strip, and the first pass's sums
     taken over them alone (in `cover2`, `area2`) give its area in each
     pixel. *)
  fun fillPathSmooth (c as { clip, ... } : canvas) rule (edges, flats : flat list) color =
    let
      val (cx0, cy0, cx1, cy1) = !clip
      val w = cx1 - cx0
    in
      if w <= 0 orelse cy1 <= cy0 then ()
      else
        let
          val cover = Array.array (w, 0.0)
          val area = Array.array (w, 0.0)
          val pieces = Array.array (w, 0)
          val crowded = ref false             (* some pixel of the row has 2 *)
          val carry = ref 0.0                 (* cover left of the clip *)
          val cover2 = Array.array (w, 0.0)   (* the same three, second pass *)
          val area2 = Array.array (w, 0.0)
          val carry2 = ref 0.0
          val left = 256 * big cx0
          val right = 256 * big cx1
          val fromL = Real.fromLargeInt

          (* level edges by pixel row *)
          val flatRows = Array.array (cy1 - cy0, [] : flat list)
          val () =
            app (fn (f as { y, ... } : flat) =>
                   let val row = y div 256
                   in
                     if row < big cy0 orelse row >= big cy1 then ()
                     else
                       let val i = L.toInt row - cy0
                       in Array.update (flatRows, i, f :: Array.sub (flatRows, i)) end
                   end)
                flats

          fun piece i =
            let val n = Array.sub (pieces, i) + 1
            in Array.update (pieces, i, n); if n >= 2 then crowded := true else () end

          (* Add the part of an edge between two heights to the sums of one
             pass; `sign` is 1.0 when the inside is on its right. *)
          fun add (cover, area, carry, counted) (top, bottom) (e as { ya, yb, ... } : edge, sign) =
            let
              fun cell (col, height, twiceMeanX, sign) =
                let
                  val i = L.toInt col - cx0
                  val d = sign * fromL height
                in
                  if counted then piece i else ();
                  Array.update (cover, i, Array.sub (cover, i) + d);
                  Array.update (area, i, Array.sub (area, i) + d * fromL twiceMeanX)
                end
              fun xAt y = edgeX e y
              val y0 = L.max (ya, top)
              val y1 = L.min (yb, bottom)
            in
              if y0 >= y1 then ()
              else
                let val (xTop, xBottom) = (xAt y0, xAt y1)
                in
                  if xTop = xBottom then
                    if xTop < left then carry := !carry + sign * fromL (y1 - y0)
                    else if xTop >= right then ()
                    else
                      let val col = xTop div 256
                      in cell (col, y1 - y0, 2 * (xTop - 256 * col), sign) end
                  else
                    let
                      val ((xl, yl), (xr, yr)) =
                        if xTop < xBottom then ((xTop, y0), (xBottom, y1))
                        else ((xBottom, y1), (xTop, y0))
                      fun yAt x = if x <= xl then yl else if x >= xr then yr
                                  else yl + (2 * (x - xl) * (yr - yl) + (xr - xl))
                                            div (2 * (xr - xl))
                      val last = L.min (ceilDiv (xr, 256) - 1, big cx1 - 1)
                      fun go col =
                        if col > last then ()
                        else
                          let
                            val base = 256 * col
                            val xs = L.max (xl, base)
                            val xe = L.min (xr, base + 256)
                          in
                            cell (col, L.abs (yAt xe - yAt xs),
                                  (xs - base) + (xe - base), sign);
                            go (col + 1)
                          end
                    in
                      if xl < left
                      then carry := !carry
                                    + sign * fromL (L.abs (yAt (L.min (xr, left)) - yl))
                      else ();
                      go (L.max (xl div 256, big cx0))
                    end
                end
            end

          (* a level edge is one piece in each pixel it passes through *)
          fun addFlat ({ x0, x1, ... } : flat) =
            eachIn (cx0, cx1) (x0 div 256, ceilDiv (x1, 256) - 1) (fn x => piece (x - cx0))

          (* Second pass.  Strip heights are whole 1/256 pixels from the top
             of the row. *)
          fun strips (top, active, level : flat list) =
            let
              fun inRow v = let val d = v - top
                            in if d > 0 andalso d < 256 then [L.toInt d] else [] end
              val corners =
                List.concat (map (fn (_, { ya, yb, ... } : edge) => inRow ya @ inRow yb) active)
                @ List.concat (map (fn ({ y, ... } : flat) => inRow y) level)
              val cuts = sortBy (op <=) (List.tabulate (17, fn k => 16 * k) @ corners)
              val toSecond = add (cover2, area2, carry2, false)
              (* The edges that cross the strip, left to right, with their
                 x at its top and bottom.  If two of them change places on
                 the way down they cross inside the strip, and the strip is
                 halved until none do or it is 1/256 pixel high. *)
              fun strip (lo, hi) =
                let
                  val range as (yTop, yBottom) = (top + big lo, top + big hi)
                  fun crossing ((_, e as { ya, yb, ... } : edge), acc) =
                    if ya < yBottom andalso yb > yTop
                    then (edgeX e yTop, edgeX e yBottom, e) :: acc
                    else acc
                  val ordered =
                    sortBy (fn ((a : L.int, a', _), (b, b', _)) =>
                              a < b orelse (a = b andalso a' <= b'))
                           (foldl crossing [] active)
                  fun untangled ((_, a : L.int, _) :: (rest as (_, b, _) :: _)) =
                        a <= b andalso untangled rest
                    | untangled _ = true
                  fun sweep ((_, _, e as { dir, ... } : edge) :: rest, winding) =
                        let
                          val wasIn = inside rule winding
                          val isIn = inside rule (winding + dir)
                        in
                          if wasIn = isIn then ()
                          else toSecond range (e, if isIn then 1.0 else ~1.0);
                          sweep (rest, winding + dir)
                        end
                    | sweep ([], _) = ()
                in
                  if hi - lo > 1 andalso not (untangled ordered)
                  then (strip (lo, (lo + hi) div 2); strip ((lo + hi) div 2, hi))
                  else sweep (ordered, 0)
                end
              fun each (lo :: (rest as hi :: _)) =
                    (if lo < hi then strip (lo, hi) else (); each rest)
                | each _ = ()
            in each cuts end

          fun row (y, active) =
            let
              val top = 256 * big y
              val level = Array.sub (flatRows, y - cy0)
              val () = (carry := 0.0; carry2 := 0.0; crowded := false)
              val toFirst = add (cover, area, carry, true) (top, top + 256)
              val () = app (fn (_, e) => toFirst (e, Real.fromInt (#dir e))) active
              val () = app addFlat level
              val () = if !crowded then strips (top, active, level) else ()
              fun sweep (i, running, running2) =
                if i >= w then ()
                else
                  let
                    val running = running + Array.sub (cover, i)
                    val running2 = running2 + Array.sub (cover2, i)
                    val covered =
                      if Array.sub (pieces, i) >= 2 then
                        Real.max (0.0, Real.min (131072.0,
                                                 512.0 * running2 - Array.sub (area2, i)))
                      else
                        let val v = Real.abs (512.0 * running - Array.sub (area, i))
                        in
                          case rule of
                            NonZero => Real.min (v, 131072.0)
                          | EvenOdd =>
                              let val m = Real.rem (v, 262144.0)
                              in if m > 131072.0 then 262144.0 - m else m end
                        end
                    val coverage = (Real.round covered * 255 + 65536) div 131072
                  in
                    Array.update (cover, i, 0.0);
                    Array.update (area, i, 0.0);
                    Array.update (pieces, i, 0);
                    Array.update (cover2, i, 0.0);
                    Array.update (area2, i, 0.0);
                    if coverage > 0
                    then blend c (cx0 + i, y) (scaled color coverage) else ();
                    sweep (i + 1, running, running2)
                  end
            in sweep (0, !carry, !carry2) end
        in
          scanEdges c (edges,
                       fn (e : edge) => #ya e div 256,
                       fn (e : edge) => ceilDiv (#yb e, 256) - 1) row
        end
    end

  fun fillPathInto c { rule, antialias, contours } color =
    let val (edges, flats) = foldl contourEdges ([], []) contours
    in
      if antialias then fillPathSmooth c rule (edges, flats) color
      else fillPathSharp c rule edges color
    end

  (* --- strokes --- *)

  (* How an open end is finished: left alone, rounded, or pushed out along
     the line by a distance. *)
  datatype ending = Flat | Rounded | Extended of real

  (* n points evenly round the unit circle, n a power of two >= 4, found by
     halving arcs.  Only +, /, and sqrt are used, which round the same way
     everywhere, unlike sin and cos. *)
  fun unitCircle n =
    let
      fun mid ((ax, ay), (bx, by)) =
        let
          val (mx, my) = (ax + bx, ay + by)
          val len = Math.sqrt (mx * mx + my * my)
        in (mx / len, my / len) end
      fun refine pts =
        let
          fun go (a :: (rest as b :: _)) = a :: mid (a, b) :: go rest
            | go [a] = [a, mid (a, hd pts)]
            | go [] = []
        in go pts end
      fun grow pts = if length pts >= n then pts else grow (refine pts)
    in grow [(1.0, 0.0), (0.0, 1.0), (~1.0, 0.0), (0.0, ~1.0)] end

  (* A polygon within 1/10 pixel of the circle. *)
  fun disc ((cx, cy), r) : (real * real) list =
    let
      fun sides n = if n >= 512 orelse real n >= 7.0 * Math.sqrt r then n
                    else sides (2 * n)
    in map (fn (ux, uy) => (cx + r * ux, cy + r * uy)) (unitCircle (sides 8)) end

  (* Twice the signed area. *)
  fun area2 (pts : (real * real) list) =
    case pts of
      [] => 0.0
    | first :: _ =>
        let
          fun go ((x0, y0) :: (rest as (x1, y1) :: _), acc) =
                go (rest, acc + (x0 * y1 - x1 * y0))
            | go ([(x0, y0)], acc) = acc + (x0 * #2 first - #1 first * y0)
            | go ([], acc) = acc
        in go (pts, 0.0) end

  (* Every piece of a stroke goes round the same way, so that a non-zero
     fill of all of them is their union. *)
  fun positive pts = if area2 pts < 0.0 then rev pts else pts

  (* The piece that fills the outside of a corner at v between a segment
     arriving in unit direction u1 and one leaving in u2. *)
  fun joinPiece (join, hw, limit) ((vx, vy), (u1x, u1y), (u2x, u2y)) =
    let
      val cross = u1x * u2y - u1y * u2x
      val dot = u1x * u2x + u1y * u2y
    in
      if Real.== (cross, 0.0) andalso dot > 0.0 then []    (* straight on *)
      else
        case join of
          RoundJoin => [disc ((vx, vy), hw)]
        | _ =>
            let
              (* the outer side is away from the turn *)
              val s = if cross > 0.0 then ~ hw else hw
              val a = (vx + s * ~ u1y, vy + s * u1x)
              val b = (vx + s * ~ u2y, vy + s * u2x)
              val mitered =
                case join of
                  MiterJoin => 2.0 <= limit * limit * (1.0 + dot)
                | _ => false
            in
              if mitered then
                let val k = s / (1.0 + dot)
                in [positive [(vx, vy), a,
                              (vx + k * (~ u1y - u2y), vy + k * (u1x + u2x)), b]]
                end
              else [positive [(vx, vy), a, b]]
            end
    end

  fun samePoint ((ax, ay) : real * real, (bx, by)) =
    Real.== (ax, bx) andalso Real.== (ay, by)

  (* The convex pieces whose union is the stroke of half-width hw. *)
  fun strokePieces { hw, ending, join, miterLimit, closed } pts =
    let
      fun dedupe (p :: (rest as q :: _)) =
            if samePoint (p, q) then dedupe rest else p :: dedupe rest
        | dedupe pts = pts
      val pts = dedupe pts
      val pts =
        if closed then
          case (pts, rev pts) of
            (first :: _ :: _, last :: earlier) =>
              if samePoint (first, last) then rev earlier else pts
          | _ => pts
        else pts
    in
      case pts of
        [] => []
      | [(x, y)] =>
          (case ending of
             Flat => []
           | Rounded => [disc ((x, y), hw)]
           | Extended _ => [[(x - hw, y - hw), (x + hw, y - hw),
                             (x + hw, y + hw), (x - hw, y + hw)]])
      | first :: _ =>
          let
            fun unit ((px, py), (qx, qy)) =
              let
                val (dx, dy) = (qx - px, qy - py)
                val len = Math.sqrt (dx * dx + dy * dy)
              in (dx / len, dy / len) end
            fun segments (p :: (rest as q :: _)) = (p, q, unit (p, q)) :: segments rest
              | segments [p] = if closed then [(p, first, unit (p, first))] else []
              | segments [] = []
            val segs = segments pts
            (* the rectangle of one segment; an open path's two outer ends
               may be pushed out first.  (The ends are moved here, in a
               separate step, and not inside `quad` by an amount that is 0.0
               for the other ends: Poly/ML 5.9.2 on arm64 fails to compile
               that form, "asFPReg raised while compiling".) *)
            fun pushStart e ((px, py), q, u as (ux, uy)) =
              ((px - ux * e, py - uy * e), q, u)
            fun pushEnd e (p, (qx, qy), u as (ux, uy)) =
              (p, (qx + ux * e, qy + uy * e), u)
            fun pushLast e [s] = [pushEnd e s]
              | pushLast e (s :: rest) = s :: pushLast e rest
              | pushLast _ [] = []
            val bodies =
              case (closed, ending, segs) of
                (false, Extended e, s :: rest) => pushLast e (pushStart e s :: rest)
              | _ => segs
            fun quad ((px, py), (qx, qy), (ux, uy)) =
              let val (nx, ny) = (~ uy * hw, ux * hw)
              in
                positive [(px + nx, py + ny), (qx + nx, qy + ny),
                          (qx - nx, qy - ny), (px - nx, py - ny)]
              end
            val joint = joinPiece (join, hw, miterLimit)
            fun joins ((_, q, u1) :: (rest as (_, _, u2) :: _)) =
                  joint (q, u1, u2) @ joins rest
              | joins [(_, q, u1)] =
                  if closed then joint (q, u1, #3 (hd segs)) else []
              | joins [] = []
            val caps =
              case (closed, ending) of
                (false, Rounded) =>
                  [disc (first, hw), disc (#2 (List.last segs), hw)]
              | _ => []
          in map quad bodies @ joins segs @ caps end
    end

  fun allFinite pts =
    List.all (fn (x, y) => Real.isFinite x andalso Real.isFinite y) pts

  fun strokeInto c { width, ending, join, miterLimit, closed, antialias } pts color =
    if width > 0.0 andalso Real.isFinite width andalso allFinite pts then
      fillPathInto c
        { rule = NonZero, antialias = antialias,
          contours = strokePieces { hw = width / 2.0, ending = ending, join = join,
                                    miterLimit = miterLimit, closed = closed } pts }
        color
    else ()

  fun strokePolylineInto c { width, cap, join, miterLimit, closed, antialias } pts color =
    strokeInto c
      { width = width,
        ending = (case cap of ButtCap => Flat
                            | RoundCap => Rounded
                            | SquareCap => Extended (width / 2.0)),
        join = join, miterLimit = miterLimit, closed = closed,
        antialias = antialias } pts color

  fun center (x, y) = (Real.fromInt x + 0.5, Real.fromInt y + 0.5)

  fun thickLineInto c { x0, y0, x1, y1, width } color =
    if width <= 0 then ()
    else if width = 1
    then drawLine c (bigPt (x0, y0)) (bigPt (x1, y1)) color
    else
      strokeInto c
        { width = Real.fromInt width, ending = Extended 0.5, join = BevelJoin,
          miterLimit = 10.0, closed = false, antialias = false }
        [center (x0, y0), center (x1, y1)] color

  fun strokePolygonInto c { width, join } pts color =
    if width <= 0 then ()
    else if width = 1 then polygonInto c pts color
    else
      strokeInto c
        { width = Real.fromInt width, ending = Extended 0.5, join = join,
          miterLimit = 10.0,
          (* one or two points have no inside to close round *)
          closed = (case pts of [_] => false | [_, _] => false | _ => true),
          antialias = false }
        (map center pts) color

  (* --- anti-aliased outlines --- *)

  fun blendL (c as { width, arr, ... } : canvas) (x, y) color =
    if inClipL c (x, y)
    then blendAt (arr, 4 * (L.toInt y * width + L.toInt x)) color else ()

  (* Xiaolin Wu's line with whole-number endpoints: after k steps along the
     longer axis the line is k*minor/major along the shorter one, and the two
     pixels either side of that share a coverage of 255 by the fraction. *)
  fun lineAAInto (c as { clip, ... } : canvas) { x0, y0, x1, y1 } color =
    let
      val (cx0, cy0, cx1, cy1) = !clip
      val (p, q) = (bigPt (x0, y0), bigPt (x1, y1))
      val ((x0, y0), (x1, y1)) =
        if #1 q < #1 p orelse (#1 q = #1 p andalso #2 q < #2 p)
        then (q, p) else (p, q)
      val dx = x1 - x0
      val dy = L.abs (y1 - y0)
      val down = y0 <= y1
      val steep = dy > dx
      val major = L.max (dx, dy)
      val minor = L.min (dx, dy)
      val (majorLo, majorHi) =
        if not steep then (big cx0 - x0, big cx1 - 1 - x0)
        else if down then (big cy0 - y0, big cy1 - 1 - y0)
        else (y0 - (big cy1 - 1), y0 - big cy0)
      fun at (k, m) =
        if steep then (x0 + m, if down then y0 + k else y0 - k)
        else (x0 + k, if down then y0 + m else y0 - m)
      fun plot (k, m, coverage) =
        if coverage > 0 then blendL c (at (k, m)) (scaled color coverage) else ()
      val last = L.min (major, majorHi)
      fun loop k =
        if k > last then ()
        else
          let
            val whole = if major = 0 then 0 else k * minor div major
            val part = k * minor - whole * major
            val upper = if major = 0 then 0
                        else L.toInt ((255 * part + major div 2) div major)
          in
            plot (k, whole, 255 - upper);
            plot (k, whole + 1, upper);
            loop (k + 1)
          end
    in loop (L.max (0, majorLo)) end

  fun needCoverage (c as { width, height, cov, ... } : canvas) =
    (needStamps c;
     if W8A.length (!cov) = width * height then ()
     else cov := W8A.array (width * height, 0w0))

  (* Give the pixel at least this coverage in the outline being collected. *)
  fun cover (c as { width, stamp, gen, cov, touched, ... } : canvas) (x, y) coverage =
    if coverage <= 0 orelse not (inClipL c (x, y)) then ()
    else
      let val i = L.toInt y * width + L.toInt x
      in
        if Array.sub (!stamp, i) <> !gen
        then (Array.update (!stamp, i, !gen);
              W8A.update (!cov, i, W8.fromInt coverage);
              touched := i :: !touched)
        else if coverage > W8.toInt (W8A.sub (!cov, i))
        then W8A.update (!cov, i, W8.fromInt coverage)
        else ()
      end

  (* Blend the collected outline. *)
  fun flushCoverage ({ arr, cov, touched, ... } : canvas) color =
    (app (fn i => blendAt (arr, 4 * i) (scaled color (W8.toInt (W8A.sub (!cov, i)))))
         (!touched);
     touched := [])

  (* Largest s with s*s <= n, n >= 0. *)
  fun isqrt (n : L.int) : L.int =
    if n < 2 then n
    else
      let
        fun above p = if p * p > n then p else above (2 * p)
        fun newton x =
          let val y = (x + n div x) div 2
          in if y >= x then x else newton y end
      in newton (above 1) end

  (* Offsets o >= 0 for which center + o or center - o can lie within one
     pixel of lo..hi-1; (1, 0) if there are none. *)
  fun offsetsNear (center : L.int, lo, hi) =
    let
      val (lo, hi) = (big lo - 1, big hi)
      val nearest = if center < lo then lo - center
                    else if center > hi then center - hi else 0
      val farthest = L.max (hi - center, center - lo)
    in if hi < lo then (1, 0) else (nearest, farthest) end

  (* Where the slope of the outline is at most 1, each column holds one point
     of the true curve: its height, in 1/256 pixel, is found with an integer
     square root, and the two pixels either side of it share a coverage of
     255.  Where the slope is steeper the same is done per row.  The two
     passes overlap by a pixel so that no gap opens between them, and a pixel
     reached twice keeps the larger coverage. *)
  fun ellipseAAInto (c as { clip, ... } : canvas) (e as { cx, cy, rx, ry }) color =
    let
      val center as (bx, by) = bigPt (cx, cy)
      val (cx0, cy0, cx1, cy1) = !clip
    in
      if rx < 0 orelse ry < 0
         orelse not (meets c (bx - big rx - 1, by - big ry - 1,
                              bx + big rx + 1, by + big ry + 1))
      then ()
      else
        (needCoverage c;
         nextGen c;
         if rx = 0 then      (* a column, or one pixel; only its visible part *)
           eachRow c (by - big ry, by + big ry) (fn y => cover c (bx, big y) 255)
         else if ry = 0 then (* a row *)
           eachCol c (bx - big rx, bx + big rx) (fn x => cover c (big x, by) 255)
         else
           let
             val a2 = big rx * big rx
             val b2 = big ry * big ry
             fun plot (x : L.int, y : L.int, v) =
               (cover c (bx + x, by + y) v; cover c (bx - x, by + y) v;
                cover c (bx + x, by - y) v; cover c (bx - x, by - y) v)
             (* one pass: `along` runs over the offsets 0..limit on one axis
                that can be visible; `place` puts (along, across) in x, y
                order *)
             fun pass (r2, other2, limit, (nearest, farthest), place) =
               let
                 val last = L.min (limit, farthest)
                 fun go t =
                   if t > last then ()
                   else
                     let
                       val h = isqrt (other2 * (r2 - t * t) * 65536 div r2)
                       val whole = h div 256
                       val part = L.toInt (h - 256 * whole)
                     in
                       plot (place (t, whole, 255 - part));
                       plot (place (t, whole + 1, part));
                       go (t + 1)
                     end
               in go nearest end
             val xLimit = L.min (big rx, isqrt (a2 * a2 div (a2 + b2)) + 1)
             val yLimit = L.min (big ry, isqrt (b2 * b2 div (a2 + b2)) + 1)
           in
             pass (a2, b2, xLimit, offsetsNear (bx, cx0, cx1),
                   fn (t, u, v) => (t, u, v));
             pass (b2, a2, yLimit, offsetsNear (by, cy0, cy1),
                   fn (t, u, v) => (u, t, v))
           end;
         flushCoverage c color)
    end

  fun circleAAInto c { cx, cy, r } color =
    ellipseAAInto c { cx = cx, cy = cy, rx = r, ry = r } color

  (* --- the canvas API --- *)

  fun withCanvas img f =
    let val c = toCanvas img in f c : unit; freeze c end

  structure Canvas =
  struct
    fun size ({ width, height, ... } : canvas) = (width, height)

    fun getPixel ({ width, height, arr, ... } : canvas) (x, y) : rgba8 option =
      if x < 0 orelse y < 0 orelse x >= width orelse y >= height then NONE
      else
        let val off = 4 * (y * width + x)
        in SOME { r = W8A.sub (arr, off), g = W8A.sub (arr, off + 1),
                  b = W8A.sub (arr, off + 2), a = W8A.sub (arr, off + 3) }
        end

    val toImage = freeze

    fun setMode ({ mode, ... } : canvas) m = mode := m
    fun getMode ({ mode, ... } : canvas) = !mode

    fun setClip ({ width, height, clip, ... } : canvas) { x, y, w, h } =
      let
        val x0 = L.max (big x, 0)
        val y0 = L.max (big y, 0)
        val x1 = L.min (big x + big w, big width)
        val y1 = L.min (big y + big h, big height)
      in
        clip := (if x0 >= x1 orelse y0 >= y1 then (0, 0, 0, 0)
                 else (L.toInt x0, L.toInt y0, L.toInt x1, L.toInt y1))
      end
    fun resetClip ({ width, height, clip, ... } : canvas) =
      clip := (0, 0, width, height)
    fun getClip ({ clip, ... } : canvas) =
      let val (x0, y0, x1, y1) = !clip
      in { x = x0, y = y0, w = x1 - x0, h = y1 - y0 } end

    val setPixel = store
    val blendPixel = blend

    (* a shape that follows the mode *)
    fun shape into c a color = (beginShape c; into c a color)

    fun line c = shape lineInto c
    fun rect c = shape rectInto c
    fun fillRect c = shape fillRectInto c
    fun circle c = shape circleInto c
    fun fillCircle c = shape fillCircleInto c
    fun ellipse c = shape ellipseInto c
    fun fillEllipse c = shape fillEllipseInto c
    fun arc c = shape arcInto c
    fun triangle c = shape triangleInto c
    fun fillTriangle c = shape fillTriangleInto c
    fun polyline c = shape polylineInto c
    fun fillPolygon c = shape fillPolygonInto c

    fun polygon c = shape polygonInto c
    fun roundRect c = shape roundRectInto c
    fun fillRoundRect c = shape fillRoundRectInto c
    fun pieSlice c = shape pieSliceInto c
    fun chord c = shape chordInto c
    fun ellipseArc c = shape ellipseArcInto c

    fun blit c a = blitInto false c (whole a)
    fun blitOver c a = blitInto true c (whole a)
    fun blitRegion c a = blitInto false c a
    fun blitRegionOver c a = blitInto true c a

    fun fillPath c = shape fillPathInto c
    fun strokePolyline c a pts color =
      (beginShape c; strokePolylineInto c a pts color)
    fun thickLine c = shape thickLineInto c
    fun strokePolygon c a pts color =
      (beginShape c; strokePolygonInto c a pts color)

    val lineAA = lineAAInto
    val circleAA = circleAAInto
    val ellipseAA = ellipseAAInto
  end

  (* --- the pure API: one shape per copy --- *)

  fun blank (w, h) color = Image.fill (w, h) color

  fun pure draw img a color = withCanvas img (fn c => draw c a color)

  fun setPixel img = pure Canvas.setPixel img
  fun blendPixel img = pure Canvas.blendPixel img
  fun line img = pure Canvas.line img
  fun rect img = pure Canvas.rect img
  fun fillRect img = pure Canvas.fillRect img
  fun circle img = pure Canvas.circle img
  fun fillCircle img = pure Canvas.fillCircle img
  fun ellipse img = pure Canvas.ellipse img
  fun fillEllipse img = pure Canvas.fillEllipse img
  fun arc img = pure Canvas.arc img
  fun triangle img = pure Canvas.triangle img
  fun fillTriangle img = pure Canvas.fillTriangle img
  fun polyline img = pure Canvas.polyline img
  fun fillPolygon img = pure Canvas.fillPolygon img

  fun polygon img = pure Canvas.polygon img
  fun roundRect img = pure Canvas.roundRect img
  fun fillRoundRect img = pure Canvas.fillRoundRect img
  fun pieSlice img = pure Canvas.pieSlice img
  fun chord img = pure Canvas.chord img
  fun ellipseArc img = pure Canvas.ellipseArc img

  fun blit img a = withCanvas img (fn c => Canvas.blit c a)
  fun blitOver img a = withCanvas img (fn c => Canvas.blitOver c a)
  fun blitRegion img a = withCanvas img (fn c => Canvas.blitRegion c a)
  fun blitRegionOver img a = withCanvas img (fn c => Canvas.blitRegionOver c a)

  fun fillPath img = pure Canvas.fillPath img
  fun strokePolyline img a pts color =
    withCanvas img (fn c => Canvas.strokePolyline c a pts color)
  fun thickLine img = pure Canvas.thickLine img
  fun strokePolygon img a pts color =
    withCanvas img (fn c => Canvas.strokePolygon c a pts color)

  fun lineAA img = pure Canvas.lineAA img
  fun circleAA img = pure Canvas.circleAA img
  fun ellipseAA img = pure Canvas.ellipseAA img
end
