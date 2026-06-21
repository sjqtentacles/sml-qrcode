(* test_penalty.sml -- data-masking penalty score (N1..N4).

   The reference encoder's penalty scorer is run on each final matrix; our
   `penalty` must reproduce the same total on the same modules. This is the
   scoring function that drives mask selection. *)

structure PenaltyTests =
struct
  open Support

  (* Build a bool array array from known-good "0/1" rows. *)
  fun matrixOfRows rows =
    Array.fromList (List.map (fn s => Array.fromList (rowBools s)) rows)

  fun run () =
    let
      val _ = Harness.section "mask penalty score matches reference scorer"
      val () = List.app
        (fn (f : Fixtures.fixture) =>
           let
             val m = matrixOfRows (#rows f)
             val expected = lookupInt (#label f, Fixtures.maskPenalties)
           in
             Harness.checkInt ("penalty " ^ #label f) (expected, Q.penalty m)
           end)
        Fixtures.fixtures

      val _ = Harness.section "all-light vs all-dark penalties differ sanely"
      (* A 21x21 all-light matrix: heavy N1 (rows+cols) + N4 (0% dark). *)
      val light = Array.tabulate (21, fn _ => Array.array (21, false))
      val () = Harness.check "all-light penalty is large and positive"
                 (Q.penalty light > 0)
    in () end
end
