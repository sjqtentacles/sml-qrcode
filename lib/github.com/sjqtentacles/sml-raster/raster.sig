(* raster.sig

   A small, pure 2D rasterizer over the sml-image RGBA8 representation.

   Every public operation takes an `Image.image`, draws into a copy, and
   returns a new `Image.image`; the input is never mutated.  Internally each
   op works over a row-major `Word8Array.array` (4 bytes/pixel, RGBA, top-left
   origin) for efficiency and freezes it back into an `image` on the way out.

   All drawing is CLIPPED to the image bounds: pixels that fall outside the
   image are silently skipped, so drawing partially off-screen shapes is safe
   and never raises, whatever the shape's size or position.  Only pixels on
   the image are visited; round shapes that touch it additionally cost time
   proportional to their radius.

   An `image` whose `data` length is not width*height*4 raises `Image.Image`.

   Colors are `Image.rgba8` records.  `setPixel` overwrites the destination
   pixel; `blendPixel` performs source-over compositing of straight
   (non-premultiplied) colors.  With source alpha `a` and destination alpha
   `da`:

       ao        = a * 255 + da * (255 - a)
       out color = (src * a * 255 + dst * da * (255 - a) + ao div 2) div ao
       out alpha = (ao + 127) div 255

   that is, rounded to nearest.  Over an opaque destination the color is
   (src * a + dst * (255 - a) + 127) div 255 and the result stays opaque.  A
   source alpha of 0 leaves the pixel unchanged.

   BATCH DRAWING.  Each pure call copies the image once.  To draw many shapes
   for the price of one copy, use `withCanvas`: it hands a mutable `canvas`
   to a function and returns the finished image.  `Canvas` holds every
   primitive in the form `canvas -> ... -> unit`; `Raster.f img a c` always
   equals `withCanvas img (fn cv => Canvas.f cv a c)`.

   A canvas also carries two settings the pure functions do not have:

   - a compositing MODE.  `Src` (the default, and what every pure function
     uses) overwrites pixels with the color, alpha included.  `Over` blends
     the color source-over with the formula above, and each shape then
     touches each pixel exactly once, so a translucent shape has no darker
     seams where its parts overlap.
   - a CLIP rectangle.  Nothing outside it is changed, by any operation.

   ANTI-ALIASED shapes (`lineAA`, `circleAA`, `ellipseAA`, and `fillPath` /
   `strokePolyline` with `antialias = true`) always blend source-over, with
   the color's alpha scaled by pixel coverage, whatever the mode.

   COORDINATES.  The integer shapes address pixels: (x, y) is the pixel in
   column x, row y.  `fillPath` and `strokePolyline` take real coordinates on
   the continuous plane, where pixel (x, y) is the square from (x, y) to
   (x+1, y+1) and its center is (x+0.5, y+0.5).  Reals are rounded once to
   1/256 pixel, so both compilers draw the same pixels. *)

signature RASTER =
sig
  type image = Image.image
  type rgba8 = Image.rgba8

  (* Make a blank w*h image filled with the given color (wraps Image.fill). *)
  val blank : int * int -> rgba8 -> image

  (* Opaque set of a single pixel (clipped). *)
  val setPixel : image -> int * int -> rgba8 -> image

  (* Alpha-over blend of a single pixel against the existing pixel (clipped). *)
  val blendPixel : image -> int * int -> rgba8 -> image

  (* Bresenham line between two endpoints (inclusive, clipped).  Swapping the
     endpoints gives the same pixels. *)
  val line : image -> { x0 : int, y0 : int, x1 : int, y1 : int } -> rgba8 -> image

  (* Rectangle outline. *)
  val rect : image -> { x : int, y : int, w : int, h : int } -> rgba8 -> image

  (* Filled rectangle. *)
  val fillRect : image -> { x : int, y : int, w : int, h : int } -> rgba8 -> image

  (* Midpoint circle outline. *)
  val circle : image -> { cx : int, cy : int, r : int } -> rgba8 -> image

  (* Filled circle (disk). *)
  val fillCircle : image -> { cx : int, cy : int, r : int } -> rgba8 -> image

  (* Midpoint ellipse outline centered at (cx, cy) with radii (rx, ry). *)
  val ellipse : image -> { cx : int, cy : int, rx : int, ry : int } -> rgba8 -> image

  (* Filled ellipse, bounded exactly by the midpoint ellipse outline. *)
  val fillEllipse : image -> { cx : int, cy : int, rx : int, ry : int } -> rgba8 -> image

  (* Circular arc centered at (cx, cy) of radius r, over the angular sweep
     from `startAngle` to `endAngle` in radians.  Angles are measured from the
     +x axis towards the +y axis; with +y pointing down that is CLOCKWISE on
     screen, as in HTML canvas: 0 is east, pi/2 is south (the bottom of the
     circle), pi is west.  Both ends are included.  A sweep of a full turn
     (endAngle - startAngle >= 2*pi) draws the same pixels as `circle`.  The
     start may be any angle, negative included, but `endAngle` is not
     wrapped: when endAngle < startAngle nothing is drawn, so write a sweep
     that crosses 0 as, say, 1.5*pi .. 2.5*pi. *)
  val arc : image -> { cx : int, cy : int, r : int, startAngle : real, endAngle : real }
              -> rgba8 -> image

  (* Triangle outline (three edges). *)
  val triangle : image -> (int * int) * (int * int) * (int * int) -> rgba8 -> image

  (* Filled triangle (scanline), including every pixel of its outline. *)
  val fillTriangle : image -> (int * int) * (int * int) * (int * int) -> rgba8 -> image

  (* Connected sequence of line segments through the given points. *)
  val polyline : image -> (int * int) list -> rgba8 -> image

  (* Filled polygon: the pixels whose centers are inside by the even-odd rule,
     plus every pixel of the closed outline.  Fewer than two points draw
     nothing. *)
  val fillPolygon : image -> (int * int) list -> rgba8 -> image

  (* Copy `src` over the destination with its top-left at `dst` (clipped). *)
  val blit : image -> { dst : int * int, src : image } -> image

  (* ------------------------------------------------------------------ *)
  (* More shapes                                                        *)
  (* ------------------------------------------------------------------ *)

  (* Closed outline through the points: `polyline` plus the edge from the
     last point back to the first.  One point sets one pixel. *)
  val polygon : image -> (int * int) list -> rgba8 -> image

  (* Rectangle with quarter-circle corners of the given radius, which is
     limited to what fits: (min (w, h) - 1) div 2.  Radius 0 (or less) gives
     `rect` / `fillRect`; a square of side 2*radius + 1 gives `circle` /
     `fillCircle`.  The fill contains the outline.  w <= 0 or h <= 0 draws
     nothing. *)
  val roundRect     : image -> { x : int, y : int, w : int, h : int, radius : int }
                        -> rgba8 -> image
  val fillRoundRect : image -> { x : int, y : int, w : int, h : int, radius : int }
                        -> rgba8 -> image

  (* Filled sector ("pie slice"): the pixels of `fillCircle` whose direction
     from the center lies in the sweep.  Angles are as for `arc`, so the
     slice contains the matching arc, the center pixel is always set, a full
     turn gives `fillCircle` and endAngle < startAngle draws nothing. *)
  val pieSlice : image -> { cx : int, cy : int, r : int, startAngle : real, endAngle : real }
                   -> rgba8 -> image

  (* Filled circular segment: the part of `fillCircle` cut off by the straight
     line joining the two ends of the arc, on the arc's side, plus the pixels
     of the arc itself.  Angles are as for `arc`. *)
  val chord : image -> { cx : int, cy : int, r : int, startAngle : real, endAngle : real }
                -> rgba8 -> image

  (* Part of the `ellipse` outline.  As in HTML canvas, the angles are those
     of the circle the ellipse is stretched from: the point at angle t is
     (cx + rx * cos t, cy + ry * sin t).  Otherwise as `arc`; a full turn
     gives `ellipse`. *)
  val ellipseArc : image -> { cx : int, cy : int, rx : int, ry : int,
                              startAngle : real, endAngle : real }
                     -> rgba8 -> image

  (* ------------------------------------------------------------------ *)
  (* Copying                                                            *)
  (* ------------------------------------------------------------------ *)

  (* As `blit`, but each source pixel is blended source-over. *)
  val blitOver : image -> { dst : int * int, src : image } -> image

  (* Copy the part `srcRect` of `src` so that the rectangle's top-left corner
     lands on `dst`.  Parts of the rectangle outside `src` are skipped (their
     place in the destination is left alone); the rest is clipped as usual.
     `blitRegionOver` blends instead of overwriting. *)
  val blitRegion     : image -> { dst : int * int, src : image,
                                  srcRect : { x : int, y : int, w : int, h : int } }
                         -> image
  val blitRegionOver : image -> { dst : int * int, src : image,
                                  srcRect : { x : int, y : int, w : int, h : int } }
                         -> image

  (* The part of the image inside the rectangle, as a new image.  The
     rectangle is cut down to the image, so the result can be smaller than
     w x h; when nothing is left it is the 0 x 0 image. *)
  val crop : image -> { x : int, y : int, w : int, h : int } -> image

  (* ------------------------------------------------------------------ *)
  (* Paths and strokes (real coordinates, see COORDINATES above)        *)
  (* ------------------------------------------------------------------ *)

  (* Which points are inside a path that crosses itself or has several
     contours.  `EvenOdd`: those enclosed an odd number of times, so a
     contour inside another is a hole.  `NonZero`: those with a non-zero
     winding number, so a hole needs the opposite direction. *)
  datatype fillRule = EvenOdd | NonZero

  (* Fill the area enclosed by the contours.  Each contour is closed
     implicitly; one with fewer than three points encloses nothing.

     antialias = false: a pixel is set when its center is inside.  A center
     exactly on an edge belongs to the area on its right, or below, so shapes
     that share an edge never overlap and leave no gap, and the rectangle
     from (0,0) to (w,h) is exactly `fillRect {x=0, y=0, w=w, h=h}`.  The
     pixels are written in the canvas mode.

     antialias = true: each pixel is blended with the color's alpha scaled by
     the area of the pixel that the filled region covers, rounded to 1/255.
     The region is the one the rule gives: where contours overlap, NonZero
     covers the overlap once and EvenOdd leaves it out, also within a pixel.
     The area is exact in a pixel that holds one edge, and exact for any
     number of level and upright edges; where slanted edges cross or meet
     inside a pixel it can be one or two steps of 1/255 off.  A pixel that
     lies wholly inside gets exactly the color's alpha.

     A contour with a NaN or infinite coordinate is ignored; coordinates are
     limited to +-2^30. *)
  val fillPath : image -> { rule : fillRule, antialias : bool,
                            contours : (real * real) list list }
                   -> rgba8 -> image

  (* How a stroke ends, and how two of its segments meet. *)
  datatype cap  = ButtCap | RoundCap | SquareCap
  datatype join = MiterJoin | RoundJoin | BevelJoin

  (* Stroke a line of the given width centered on the path through the
     points; with `closed` the last point is joined back to the first and
     there are no caps.  A miter join longer than miterLimit * width / 2
     (measured from the corner point, as in HTML canvas, whose default limit
     is 10) becomes a bevel.  The stroke is the union of its segments, joins
     and caps, filled as by `fillPath` with NonZero and the same `antialias`:
     where they overlap, or the path crosses or retraces itself, a pixel is
     covered once.  Round parts are polygons within 1/10 pixel of a circle
     for widths up to 10000; wider ones have 512 sides.  Repeated points are
     dropped.  A path that is a single point draws a dot for `RoundCap` and
     `SquareCap` and nothing for `ButtCap`.  A width that is not above 0, or
     a NaN or infinite width or coordinate, draws nothing.  An infinite
     miterLimit never bevels and a NaN one always does; the limit's sign is
     ignored, and one between -1 and 1 always bevels.

     Because the stroke is a filled area, a width of 1 is not `line`: use
     `thickLine` when the result must agree with the integer shapes. *)
  val strokePolyline : image -> { width : real, cap : cap, join : join,
                                  miterLimit : real, closed : bool,
                                  antialias : bool }
                         -> (real * real) list -> rgba8 -> image

  (* A line `width` pixels wide between two pixels.  Width 1 is exactly
     `line`; width <= 0 draws nothing.  Wider lines are strokes between the
     two pixel centers that also cover both end pixels in full, so a
     horizontal or vertical one is a `fillRect` of thickness `width` over the
     same pixels as `line` (for an even width the extra row is the one above,
     or the column to the left), and one from a pixel to itself is a square
     of side `width`, not a row.  Wider than 1, coordinates are limited as
     for `fillPath`. *)
  val thickLine : image -> { x0 : int, y0 : int, x1 : int, y1 : int, width : int }
                    -> rgba8 -> image

  (* Closed outline `width` pixels wide through pixel centers.  Width 1 is
     exactly `polygon`; width <= 0 draws nothing.  Miter joins use limit 10.
     Two points give `thickLine`, and one point a square of side `width`. *)
  val strokePolygon : image -> { width : int, join : join } -> (int * int) list
                        -> rgba8 -> image

  (* ------------------------------------------------------------------ *)
  (* Anti-aliased outlines (integer arithmetic)                         *)
  (* ------------------------------------------------------------------ *)

  (* Xiaolin Wu line between two pixels.  Each step along the longer axis
     blends the two pixels the ideal line passes between, with coverages that
     add up to 255.  Horizontal, vertical and 45-degree lines touch the same
     pixels as `line`, at full coverage.  Swapping the endpoints gives the
     same result. *)
  val lineAA : image -> { x0 : int, y0 : int, x1 : int, y1 : int } -> rgba8 -> image

  (* Anti-aliased circle and ellipse outlines, one pixel wide, symmetric
     about both axes.  A zero radius degenerates as `ellipse` does. *)
  val circleAA  : image -> { cx : int, cy : int, r : int } -> rgba8 -> image
  val ellipseAA : image -> { cx : int, cy : int, rx : int, ry : int } -> rgba8 -> image

  (* ------------------------------------------------------------------ *)
  (* Batch drawing                                                      *)
  (* ------------------------------------------------------------------ *)

  (* A mutable copy of an image, alive for one `withCanvas` call. *)
  type canvas

  datatype mode = Src | Over

  (* Copy the image into a canvas (mode `Src`, clip = the whole image), run
     the function on it, and return the result as a new image.  The input
     image is not changed.  Raises `Image.Image` for an inconsistent image
     record; an exception raised by the function passes through.  A canvas
     kept after `withCanvas` returns is detached: drawing on it no longer
     affects any image. *)
  val withCanvas : image -> (canvas -> unit) -> image

  structure Canvas :
  sig
    (* (width, height) *)
    val size : canvas -> int * int

    (* The current pixel, or NONE outside the image.  Ignores the clip. *)
    val getPixel : canvas -> int * int -> rgba8 option

    (* A snapshot of the canvas as it is now. *)
    val toImage : canvas -> image

    val setMode : canvas -> mode -> unit
    val getMode : canvas -> mode

    (* Restrict all drawing to the rectangle, cut down to the image.  This
       replaces the previous clip rather than intersecting with it.  An empty
       rectangle (w <= 0 or h <= 0, or wholly off the image) stops all
       drawing.  `resetClip` restores the whole image.  `getClip` returns the
       clip in effect, {x=0, y=0, w=0, h=0} when it is empty. *)
    val setClip   : canvas -> { x : int, y : int, w : int, h : int } -> unit
    val resetClip : canvas -> unit
    val getClip   : canvas -> { x : int, y : int, w : int, h : int }

    (* `setPixel` always overwrites and `blendPixel` always blends, whatever
       the mode; likewise `blit` / `blitRegion` copy and `blitOver` /
       `blitRegionOver` blend.  Every other shape follows the mode. *)
    val setPixel   : canvas -> int * int -> rgba8 -> unit
    val blendPixel : canvas -> int * int -> rgba8 -> unit

    val line         : canvas -> { x0 : int, y0 : int, x1 : int, y1 : int } -> rgba8 -> unit
    val rect         : canvas -> { x : int, y : int, w : int, h : int } -> rgba8 -> unit
    val fillRect     : canvas -> { x : int, y : int, w : int, h : int } -> rgba8 -> unit
    val circle       : canvas -> { cx : int, cy : int, r : int } -> rgba8 -> unit
    val fillCircle   : canvas -> { cx : int, cy : int, r : int } -> rgba8 -> unit
    val ellipse      : canvas -> { cx : int, cy : int, rx : int, ry : int } -> rgba8 -> unit
    val fillEllipse  : canvas -> { cx : int, cy : int, rx : int, ry : int } -> rgba8 -> unit
    val arc          : canvas -> { cx : int, cy : int, r : int,
                                   startAngle : real, endAngle : real } -> rgba8 -> unit
    val triangle     : canvas -> (int * int) * (int * int) * (int * int) -> rgba8 -> unit
    val fillTriangle : canvas -> (int * int) * (int * int) * (int * int) -> rgba8 -> unit
    val polyline     : canvas -> (int * int) list -> rgba8 -> unit
    val fillPolygon  : canvas -> (int * int) list -> rgba8 -> unit

    val polygon       : canvas -> (int * int) list -> rgba8 -> unit
    val roundRect     : canvas -> { x : int, y : int, w : int, h : int, radius : int }
                          -> rgba8 -> unit
    val fillRoundRect : canvas -> { x : int, y : int, w : int, h : int, radius : int }
                          -> rgba8 -> unit
    val pieSlice      : canvas -> { cx : int, cy : int, r : int,
                                    startAngle : real, endAngle : real } -> rgba8 -> unit
    val chord         : canvas -> { cx : int, cy : int, r : int,
                                    startAngle : real, endAngle : real } -> rgba8 -> unit
    val ellipseArc    : canvas -> { cx : int, cy : int, rx : int, ry : int,
                                    startAngle : real, endAngle : real } -> rgba8 -> unit

    val blit           : canvas -> { dst : int * int, src : image } -> unit
    val blitOver       : canvas -> { dst : int * int, src : image } -> unit
    val blitRegion     : canvas -> { dst : int * int, src : image,
                                     srcRect : { x : int, y : int, w : int, h : int } }
                           -> unit
    val blitRegionOver : canvas -> { dst : int * int, src : image,
                                     srcRect : { x : int, y : int, w : int, h : int } }
                           -> unit

    val fillPath       : canvas -> { rule : fillRule, antialias : bool,
                                     contours : (real * real) list list }
                           -> rgba8 -> unit
    val strokePolyline : canvas -> { width : real, cap : cap, join : join,
                                     miterLimit : real, closed : bool,
                                     antialias : bool }
                           -> (real * real) list -> rgba8 -> unit
    val thickLine      : canvas -> { x0 : int, y0 : int, x1 : int, y1 : int, width : int }
                           -> rgba8 -> unit
    val strokePolygon  : canvas -> { width : int, join : join } -> (int * int) list
                           -> rgba8 -> unit

    val lineAA    : canvas -> { x0 : int, y0 : int, x1 : int, y1 : int } -> rgba8 -> unit
    val circleAA  : canvas -> { cx : int, cy : int, r : int } -> rgba8 -> unit
    val ellipseAA : canvas -> { cx : int, cy : int, rx : int, ry : int } -> rgba8 -> unit
  end
end
