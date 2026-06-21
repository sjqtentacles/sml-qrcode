(* entry.sml -- runs every suite, prints the summary, exits with status. *)

fun runAllSuites () =
  ( Harness.reset ()
  ; GfTests.run ()
  ; MatrixTests.run ()
  ; PenaltyTests.run ()
  ; ImageTests.run ()
  ; Harness.run () )

fun main () =
  OS.Process.exit
    (if runAllSuites () then OS.Process.success else OS.Process.failure)
