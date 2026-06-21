(* test_image.sml -- toImage rendering into an sml-image RGBA8 image. *)

structure ImageTests =
struct
  open Support

  fun isBlack ({ r, g, b, a } : Image.rgba8) =
    r = 0w0 andalso g = 0w0 andalso b = 0w0 andalso a = 0w255
  fun isWhite ({ r, g, b, a } : Image.rgba8) =
    r = 0w255 andalso g = 0w255 andalso b = 0w255 andalso a = 0w255

  fun run () =
    let
      val _ = Harness.section "toImage dimensions and quiet zone"
      val m = Q.encode { data = "HELLO WORLD", ec = Q.Q }
      val n = Q.size m  (* 21 for version 1 *)
      val scale = 4
      val quiet = 2
      val img = Q.toImage { scale = scale, quiet = quiet } m
      val expectSide = (n + 2 * quiet) * scale
      val () = Harness.checkInt "image width" (expectSide, #width img)
      val () = Harness.checkInt "image height" (expectSide, #height img)

      val _ = Harness.section "toImage pixel colors"
      (* The top-left module of a QR finder pattern is always dark. *)
      val px0 = Image.getPixel img (quiet * scale, quiet * scale)
      val () = Harness.check "top-left finder module is black" (isBlack px0)
      (* The quiet zone is white. *)
      val () = Harness.check "quiet-zone corner is white"
                 (isWhite (Image.getPixel img (0, 0)))
      (* A dark module fills its whole scale x scale block. *)
      val () = Harness.check "dark module block is fully black"
                 (isBlack (Image.getPixel img
                    (quiet * scale + scale - 1, quiet * scale + scale - 1)))

      val _ = Harness.section "toImage argument validation"
      val () = Harness.checkRaises "scale 0 raises"
                 (fn () => Q.toImage { scale = 0, quiet = 1 } m)
    in () end
end
