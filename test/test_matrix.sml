(* test_matrix.sml -- end-to-end module matrices vs known-good reference output.

   Each fixture matrix is the exact output of an independent reference encoder
   (segno, ISO/IEC 18004). Matching the full matrix validates the entire
   pipeline including version selection, mode selection, RS block interleaving,
   pattern layout, format/version information, and -- because the data-mask is
   chosen by lowest penalty -- the mask SELECTION as well. *)

structure MatrixTests =
struct
  open Support

  fun run () =
    let
      val _ = Harness.section "encode: full module matrix matches reference"
      val () = List.app
        (fn (f : Fixtures.fixture) =>
           let
             val ec = ecOfIndex (#ec f)
             val m = Q.encode { data = #content f, ec = ec }
           in
             Harness.check
               ("matrix " ^ #label f ^ " (v" ^ Int.toString (#version f)
                ^ "-" ^ ecName ec ^ ")")
               (matrixEq (m, #rows f))
           end)
        Fixtures.fixtures

      val _ = Harness.section "encode: matrix dimensions = 4*version + 17"
      val () = List.app
        (fn (f : Fixtures.fixture) =>
           let
             val m = Q.encode { data = #content f, ec = ecOfIndex (#ec f) }
           in
             Harness.checkInt ("size " ^ #label f)
               (4 * (#version f) + 17, Q.size m)
           end)
        Fixtures.fixtures

      val _ = Harness.section "encodeSymbol: auto-selected version and mask"
      val () = List.app
        (fn (f : Fixtures.fixture) =>
           let
             val s = Q.encodeSymbol { data = #content f, ec = ecOfIndex (#ec f) }
           in
             Harness.checkInt ("version " ^ #label f) (#version f, #version s);
             Harness.checkInt ("selected mask " ^ #label f) (#mask f, #mask s)
           end)
        Fixtures.fixtures
    in () end
end
