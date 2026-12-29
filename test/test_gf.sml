(* test_gf.sml -- GF(256) field laws and Reed-Solomon vectors.

   The generator polynomials and the per-block (data -> EC) codeword vectors are
   the exact output of an independent reference encoder (segno), cross-checked
   against the canonical Thonky "HELLO WORLD" v1-Q worked example. *)

structure GfTests =
struct
  open Support

  fun run () =
    let
      val _ = Harness.section "GF(256) antilog / log"

      (* exp[i] = alpha^i for known indices (primitive poly 0x11d). *)
      val () = List.app
        (fn (i, v) =>
           Harness.checkInt ("Gf.exp " ^ Int.toString i) (v, Q.Gf.exp i))
        Fixtures.gfExpSamples
      val () = List.app
        (fn (i, v) =>
           Harness.checkInt ("Gf.log " ^ Int.toString i) (v, Q.Gf.log i))
        Fixtures.gfLogSamples

      val _ = Harness.section "GF(256) field laws"
      (* addition is xor; it is its own inverse *)
      val () = Harness.checkInt "add is xor" (0, Q.Gf.add (123, 123))
      val () = Harness.checkInt "add 0 identity" (200, Q.Gf.add (200, 0))
      (* multiplication identities *)
      val () = Harness.checkInt "mul by 0" (0, Q.Gf.mul (0, 57))
      val () = Harness.checkInt "mul by 1" (57, Q.Gf.mul (1, 57))
      val () = Harness.checkInt "mul commutes"
                 (Q.Gf.mul (53, 17), Q.Gf.mul (17, 53))
      (* x * inv x = 1 for all nonzero x *)
      val () =
        let
          val ok = ref true
          fun loop x =
            if x > 255 then ()
            else ( if Q.Gf.mul (x, Q.Gf.inv x) <> 1 then ok := false else ()
                 ; loop (x + 1) )
        in loop 1; Harness.check "x * inv x = 1 for all nonzero x" (!ok) end
      (* distributivity over a few samples *)
      val () = Harness.checkInt "distributive"
                 ( Q.Gf.mul (7, Q.Gf.add (19, 200))
                 , Q.Gf.add (Q.Gf.mul (7, 19), Q.Gf.mul (7, 200)) )
      val () = Harness.checkInt "Gf.pow 2^8 = 0x11d low byte" (29, Q.Gf.pow (2, 8))
      val () = Harness.checkInt "Gf.exp 255 wraps to 1" (1, Q.Gf.exp 255)

      val _ = Harness.section "Reed-Solomon generator polynomials"
      val () = List.app
        (fn (n, exps) =>
           Harness.checkIntList ("rsGeneratorExp " ^ Int.toString n)
             (exps, Q.rsGeneratorExp n))
        Fixtures.genPolyExp

      val _ = Harness.section "Reed-Solomon EC codewords (reference vectors)"
      val () = List.app
        (fn { label, data, ec } =>
           Harness.checkIntList ("rsEncode " ^ label)
             (ec, Q.rsEncode (data, List.length ec)))
        Fixtures.rsVectors

      val _ = Harness.section "Gf.pow with large exponents"
      (* log 142 = 254, so log * k passes 2^31 long before k does. *)
      val () = Harness.checkInt "Gf.pow (142, 10000000)"
                 (Q.Gf.exp 80, Q.Gf.pow (142, 10000000))
      val () = Harness.checkInt "Gf.pow (2, 2147483647)"
                 (Q.Gf.exp 127, Q.Gf.pow (2, 2147483647))
      val () = Harness.checkInt "Gf.pow (142, ~10000000) is the inverse"
                 (Q.Gf.inv (Q.Gf.pow (142, 10000000)), Q.Gf.pow (142, ~10000000))
      val () = Harness.checkInt "Gf.pow (2, 255) wraps to 1" (1, Q.Gf.pow (2, 255))

      val _ = Harness.section "Reed-Solomon length boundaries"
      fun raisesQR f = (ignore (f ()); false) handle Q.QR _ => true | _ => false
      val () = Harness.checkIntList "rsGeneratorExp 0 = []" ([], Q.rsGeneratorExp 0)
      val () = Harness.checkIntList "rsGeneratorExp 1 = [0]" ([0], Q.rsGeneratorExp 1)
      val () = Harness.checkIntList "rsEncode with ecLen 0 = []"
                 ([], Q.rsEncode ([1, 2, 3], 0))
      val () = Harness.checkIntList "rsEncode with ecLen 1 is the xor"
                 ([0], Q.rsEncode ([1, 2, 3], 1))
      val () = Harness.check "rsGeneratorExp ~1 raises QR"
                 (raisesQR (fn () => Q.rsGeneratorExp ~1))
      val () = Harness.check "rsEncode with ecLen ~1 raises QR"
                 (raisesQR (fn () => Q.rsEncode ([1, 2, 3], ~1)))
    in () end
end
