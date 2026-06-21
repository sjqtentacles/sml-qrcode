(* support.sml -- shared helpers for the QR test suites. *)

structure Support =
struct
  structure Q = QrCode

  fun ecOfIndex 0 = Q.L
    | ecOfIndex 1 = Q.M
    | ecOfIndex 2 = Q.Q
    | ecOfIndex 3 = Q.H
    | ecOfIndex n = raise Fail ("bad ec index " ^ Int.toString n)

  fun ecName Q.L = "L" | ecName Q.M = "M" | ecName Q.Q = "Q" | ecName Q.H = "H"

  (* "0/1" string -> bool list (true = dark). *)
  fun rowBools s =
    List.map (fn c => c = #"1") (String.explode s)

  (* known-good rows -> bool list list. *)
  fun rowsBools rows = List.map rowBools rows

  (* a QR matrix (bool array array) -> bool list list. *)
  fun matrixBools (m : bool array array) =
    List.map (fn r => Array.foldr (op ::) [] r) (Array.foldr (op ::) [] m)

  (* render a bool list list as text, for failure messages. *)
  fun showRows rows =
    String.concatWith "\n"
      (List.map (fn r => String.implode (List.map (fn b => if b then #"1" else #"0") r)) rows)

  (* compare a computed matrix against known-good rows; report first diff. *)
  fun matrixEq (computed : bool array array, expectedRows : string list) =
    matrixBools computed = rowsBools expectedRows

  fun lookupInt (key, xs) =
    case List.find (fn (k, _) => k = key) xs of
        SOME (_, v) => v
      | NONE => raise Fail ("missing key " ^ key)
end
