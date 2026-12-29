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
   source alpha of 0 leaves the pixel unchanged. *)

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

  (* Circular arc centered at (cx, cy) of radius r, drawn over the angular
     sweep from `startAngle` counter-clockwise to `endAngle` (radians, screen
     orientation: +x right, +y down).  A sweep of a full turn (>= 2*pi) draws
     the same pixels as `circle`. *)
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
end
