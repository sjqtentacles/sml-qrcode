(* qrcode.sml

   Pure-Standard-ML QR Code (model 2) generator, conforming to ISO/IEC 18004.

   The encoding pipeline (data analysis, bit stream, Reed-Solomon over GF(256),
   block interleaving, matrix layout, and lowest-penalty mask selection) is
   implemented from scratch with no FFI and no nondeterminism, byte-identical
   across MLton and Poly/ML. The algorithm mirrors the segno reference encoder
   (the source of the checked-in fixtures) so that the produced matrices match
   it module-for-module. *)

structure QrCode :> QRCODE =
struct
  exception QR of string

  datatype ecLevel = L | M | Q | H

  (* index into the ECC spec table: L=0 M=1 Q=2 H=3 *)
  fun ecIndex L = 0 | ecIndex M = 1 | ecIndex Q = 2 | ecIndex H = 3
  (* offset added to the mask number to index FORMAT_INFO *)
  fun ecFmtOffset L = 8 | ecFmtOffset M = 0 | ecFmtOffset Q = 24 | ecFmtOffset H = 16

  (* ---- integer bitwise helpers (values stay well within Word range) ---- *)
  fun ixor (a, b) = Word.toInt (Word.xorb (Word.fromInt a, Word.fromInt b))
  fun getBit (v, k) =
    Word.andb (Word.>> (Word.fromInt v, Word.fromInt k), 0w1) = 0w1
  fun bitSet2 x = Word.andb (Word.fromInt x, 0w2) = 0w0  (* (x & 2) = 0 *)

  (* ===================================================================== *)
  (* GF(256), primitive polynomial x^8+x^4+x^3+x^2+1 (0x11d), alpha = 2.    *)
  (* ===================================================================== *)
  structure Gf =
  struct
    val expTab = Array.array (255, 1)
    val logTab = Array.array (256, 0)
    val () =
      let
        fun loop (i, x) =
          if i >= 255 then ()
          else
            ( Array.update (expTab, i, x)
            ; let val d = x * 2
                  val x' = if d >= 256 then ixor (d, 0x11d) else d
              in loop (i + 1, x') end )
      in loop (0, 1) end
    val () =
      let fun loop i =
            if i >= 255 then ()
            else ( Array.update (logTab, Array.sub (expTab, i), i); loop (i + 1) )
      in loop 0 end

    fun add (a, b) = ixor (a, b)
    fun exp n = Array.sub (expTab, n mod 255)
    fun log x = if x = 0 then raise QR "Gf.log 0" else Array.sub (logTab, x)
    fun mul (a, b) =
      if a = 0 orelse b = 0 then 0
      else exp ((log a + log b) mod 255)
    fun pow (x, k) =
      if k = 0 then 1
      else if x = 0 then 0
      else exp ((log x * (k mod 255)) mod 255)   (* reduce k first: no overflow *)
    fun inv x =
      if x = 0 then raise QR "Gf.inv 0"
      else exp ((255 - log x) mod 255)
  end

  (* ===================================================================== *)
  (* Reed-Solomon.                                                          *)
  (* ===================================================================== *)

  (* Generator-polynomial coefficients in INTEGER form (excluding the leading
     alpha^0 term), length `degree`. Computed as the product
     (x-alpha^0)(x-alpha^1)...(x-alpha^(degree-1)). *)
  fun rsGeneratorInt degree =
    if degree < 0 then raise QR "negative error-correction length"
    else if degree = 0 then []
    else
    let
      val result = Array.array (degree, 0)
      val () = Array.update (result, degree - 1, 1)
      fun outer (i, root) =
        if i >= degree then ()
        else
          ( let
              fun inner j =
                if j >= degree then ()
                else
                  ( Array.update (result, j, Gf.mul (Array.sub (result, j), root))
                  ; if j + 1 < degree then
                      Array.update (result, j,
                        Gf.add (Array.sub (result, j), Array.sub (result, j + 1)))
                    else ()
                  ; inner (j + 1) )
            in inner 0 end
          ; outer (i + 1, Gf.mul (root, 2)) )
      val () = outer (0, 1)
    in Array.foldr (op ::) [] result end

  fun rsGeneratorExp degree = List.map Gf.log (rsGeneratorInt degree)

  (* Reed-Solomon error-correction codewords for `data`, exactly `ecLen`. *)
  fun rsEncode (data, ecLen) =
    if ecLen < 0 then raise QR "negative error-correction length"
    else if ecLen = 0 then []
    else
    let
      val divisor = Vector.fromList (rsGeneratorInt ecLen)
      val result = Array.array (ecLen, 0)
      fun perByte b =
        let
          val factor = ixor (b, Array.sub (result, 0))
          (* shift register left by one *)
          fun shift i =
            if i >= ecLen - 1 then Array.update (result, ecLen - 1, 0)
            else ( Array.update (result, i, Array.sub (result, i + 1)); shift (i + 1) )
          val () = shift 0
          fun acc i =
            if i >= ecLen then ()
            else
              ( Array.update (result, i,
                  ixor (Array.sub (result, i), Gf.mul (Vector.sub (divisor, i), factor)))
              ; acc (i + 1) )
        in acc 0 end
      val () = List.app perByte data
    in Array.foldr (op ::) [] result end

  (* ===================================================================== *)
  (* Capacity / spec tables (generated from the segno reference encoder).   *)
  (* ===================================================================== *)

  (* eccSpec: (version, level(0=L,1=M,2=Q,3=H)) ->
       (ecCodewordsPerBlock, list of data-codeword counts per block) *)
  val eccSpecTable : ((int * int) * (int * int list)) list =
  [
    ((1,0),(7,[19])),((1,1),(10,[16])),((1,2),(13,[13])),((1,3),(17,[9])),
    ((2,0),(10,[34])),((2,1),(16,[28])),((2,2),(22,[22])),((2,3),(28,[16])),
    ((3,0),(15,[55])),((3,1),(26,[44])),((3,2),(18,[17,17])),((3,3),(22,[13,13])),
    ((4,0),(20,[80])),((4,1),(18,[32,32])),((4,2),(26,[24,24])),((4,3),(16,[9,9,9,9])),
    ((5,0),(26,[108])),((5,1),(24,[43,43])),((5,2),(18,[15,15,16,16])),((5,3),(22,[11,11,12,12])),
    ((6,0),(18,[68,68])),((6,1),(16,[27,27,27,27])),((6,2),(24,[19,19,19,19])),((6,3),(28,[15,15,15,15])),
    ((7,0),(20,[78,78])),((7,1),(18,[31,31,31,31])),((7,2),(18,[14,14,15,15,15,15])),((7,3),(26,[13,13,13,13,14])),
    ((8,0),(24,[97,97])),((8,1),(22,[38,38,39,39])),((8,2),(22,[18,18,18,18,19,19])),((8,3),(26,[14,14,14,14,15,15])),
    ((9,0),(30,[116,116])),((9,1),(22,[36,36,36,37,37])),((9,2),(20,[16,16,16,16,17,17,17,17])),((9,3),(24,[12,12,12,12,13,13,13,13])),
    ((10,0),(18,[68,68,69,69])),((10,1),(26,[43,43,43,43,44])),((10,2),(24,[19,19,19,19,19,19,20,20])),((10,3),(28,[15,15,15,15,15,15,16,16])),
    ((11,0),(20,[81,81,81,81])),((11,1),(30,[50,51,51,51,51])),((11,2),(28,[22,22,22,22,23,23,23,23])),((11,3),(24,[12,12,12,13,13,13,13,13,13,13,13])),
    ((12,0),(24,[92,92,93,93])),((12,1),(22,[36,36,36,36,36,36,37,37])),((12,2),(26,[20,20,20,20,21,21,21,21,21,21])),((12,3),(28,[14,14,14,14,14,14,14,15,15,15,15])),
    ((13,0),(26,[107,107,107,107])),((13,1),(22,[37,37,37,37,37,37,37,37,38])),((13,2),(24,[20,20,20,20,20,20,20,20,21,21,21,21])),((13,3),(22,[11,11,11,11,11,11,11,11,11,11,11,11,12,12,12,12])),
    ((14,0),(30,[115,115,115,116])),((14,1),(24,[40,40,40,40,41,41,41,41,41])),((14,2),(20,[16,16,16,16,16,16,16,16,16,16,16,17,17,17,17,17])),((14,3),(24,[12,12,12,12,12,12,12,12,12,12,12,13,13,13,13,13])),
    ((15,0),(22,[87,87,87,87,87,88])),((15,1),(24,[41,41,41,41,41,42,42,42,42,42])),((15,2),(30,[24,24,24,24,24,25,25,25,25,25,25,25])),((15,3),(24,[12,12,12,12,12,12,12,12,12,12,12,13,13,13,13,13,13,13])),
    ((16,0),(24,[98,98,98,98,98,99])),((16,1),(28,[45,45,45,45,45,45,45,46,46,46])),((16,2),(24,[19,19,19,19,19,19,19,19,19,19,19,19,19,19,19,20,20])),((16,3),(30,[15,15,15,16,16,16,16,16,16,16,16,16,16,16,16,16])),
    ((17,0),(28,[107,108,108,108,108,108])),((17,1),(28,[46,46,46,46,46,46,46,46,46,46,47])),((17,2),(28,[22,23,23,23,23,23,23,23,23,23,23,23,23,23,23,23])),((17,3),(28,[14,14,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15])),
    ((18,0),(30,[120,120,120,120,120,121])),((18,1),(26,[43,43,43,43,43,43,43,43,43,44,44,44,44])),((18,2),(28,[22,22,22,22,22,22,22,22,22,22,22,22,22,22,22,22,22,23])),((18,3),(28,[14,14,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15])),
    ((19,0),(28,[113,113,113,114,114,114,114])),((19,1),(26,[44,44,44,45,45,45,45,45,45,45,45,45,45,45])),((19,2),(26,[21,21,21,21,21,21,21,21,21,21,21,21,21,21,21,21,21,22,22,22,22])),((19,3),(26,[13,13,13,13,13,13,13,13,13,14,14,14,14,14,14,14,14,14,14,14,14,14,14,14,14])),
    ((20,0),(28,[107,107,107,108,108,108,108,108])),((20,1),(26,[41,41,41,42,42,42,42,42,42,42,42,42,42,42,42,42])),((20,2),(30,[24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,25,25,25,25,25])),((20,3),(28,[15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,16,16,16,16,16,16,16,16,16,16])),
    ((21,0),(28,[116,116,116,116,117,117,117,117])),((21,1),(26,[42,42,42,42,42,42,42,42,42,42,42,42,42,42,42,42,42])),((21,2),(28,[22,22,22,22,22,22,22,22,22,22,22,22,22,22,22,22,22,23,23,23,23,23,23])),((21,3),(30,[16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,17,17,17,17,17,17])),
    ((22,0),(28,[111,111,112,112,112,112,112,112,112])),((22,1),(28,[46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46])),((22,2),(30,[24,24,24,24,24,24,24,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25])),((22,3),(24,[13,13,13,13,13,13,13,13,13,13,13,13,13,13,13,13,13,13,13,13,13,13,13,13,13,13,13,13,13,13,13,13,13,13])),
    ((23,0),(30,[121,121,121,121,122,122,122,122,122])),((23,1),(28,[47,47,47,47,48,48,48,48,48,48,48,48,48,48,48,48,48,48])),((23,2),(30,[24,24,24,24,24,24,24,24,24,24,24,25,25,25,25,25,25,25,25,25,25,25,25,25,25])),((23,3),(30,[15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,16,16,16,16,16,16,16,16,16,16,16,16,16,16])),
    ((24,0),(30,[117,117,117,117,117,117,118,118,118,118])),((24,1),(28,[45,45,45,45,45,45,46,46,46,46,46,46,46,46,46,46,46,46,46,46])),((24,2),(30,[24,24,24,24,24,24,24,24,24,24,24,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25])),((24,3),(30,[16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,17,17])),
    ((25,0),(26,[106,106,106,106,106,106,106,106,107,107,107,107])),((25,1),(28,[47,47,47,47,47,47,47,47,48,48,48,48,48,48,48,48,48,48,48,48,48])),((25,2),(30,[24,24,24,24,24,24,24,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25])),((25,3),(30,[15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,16,16,16,16,16,16,16,16,16,16,16,16,16])),
    ((26,0),(28,[114,114,114,114,114,114,114,114,114,114,115,115])),((26,1),(28,[46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,47,47,47,47])),((26,2),(28,[22,22,22,22,22,22,22,22,22,22,22,22,22,22,22,22,22,22,22,22,22,22,22,22,22,22,22,22,23,23,23,23,23,23])),((26,3),(30,[16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,17,17,17,17])),
    ((27,0),(30,[122,122,122,122,122,122,122,122,123,123,123,123])),((27,1),(28,[45,45,45,45,45,45,45,45,45,45,45,45,45,45,45,45,45,45,45,45,45,45,46,46,46])),((27,2),(30,[23,23,23,23,23,23,23,23,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24])),((27,3),(30,[15,15,15,15,15,15,15,15,15,15,15,15,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16])),
    ((28,0),(30,[117,117,117,118,118,118,118,118,118,118,118,118,118])),((28,1),(28,[45,45,45,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46])),((28,2),(30,[24,24,24,24,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25])),((28,3),(30,[15,15,15,15,15,15,15,15,15,15,15,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16])),
    ((29,0),(30,[116,116,116,116,116,116,116,117,117,117,117,117,117,117])),((29,1),(28,[45,45,45,45,45,45,45,45,45,45,45,45,45,45,45,45,45,45,45,45,45,46,46,46,46,46,46,46])),((29,2),(30,[23,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24])),((29,3),(30,[15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16])),
    ((30,0),(30,[115,115,115,115,115,116,116,116,116,116,116,116,116,116,116])),((30,1),(28,[47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,48,48,48,48,48,48,48,48,48,48])),((30,2),(30,[24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25])),((30,3),(30,[15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16])),
    ((31,0),(30,[115,115,115,115,115,115,115,115,115,115,115,115,115,116,116,116])),((31,1),(28,[46,46,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47])),((31,2),(30,[24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,25])),((31,3),(30,[15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16])),
    ((32,0),(30,[115,115,115,115,115,115,115,115,115,115,115,115,115,115,115,115,115])),((32,1),(28,[46,46,46,46,46,46,46,46,46,46,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47])),((32,2),(30,[24,24,24,24,24,24,24,24,24,24,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25])),((32,3),(30,[15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16])),
    ((33,0),(30,[115,115,115,115,115,115,115,115,115,115,115,115,115,115,115,115,115,116])),((33,1),(28,[46,46,46,46,46,46,46,46,46,46,46,46,46,46,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47])),((33,2),(30,[24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25])),((33,3),(30,[15,15,15,15,15,15,15,15,15,15,15,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16])),
    ((34,0),(30,[115,115,115,115,115,115,115,115,115,115,115,115,115,116,116,116,116,116,116])),((34,1),(28,[46,46,46,46,46,46,46,46,46,46,46,46,46,46,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47])),((34,2),(30,[24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,25,25,25,25,25,25,25])),((34,3),(30,[16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,17])),
    ((35,0),(30,[121,121,121,121,121,121,121,121,121,121,121,121,122,122,122,122,122,122,122])),((35,1),(28,[47,47,47,47,47,47,47,47,47,47,47,47,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48])),((35,2),(30,[24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,25,25,25,25,25,25,25,25,25,25,25,25,25,25])),((35,3),(30,[15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16])),
    ((36,0),(30,[121,121,121,121,121,121,122,122,122,122,122,122,122,122,122,122,122,122,122,122])),((36,1),(28,[47,47,47,47,47,47,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48])),((36,2),(30,[24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,25,25,25,25,25,25,25,25,25,25])),((36,3),(30,[15,15,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16])),
    ((37,0),(30,[122,122,122,122,122,122,122,122,122,122,122,122,122,122,122,122,122,123,123,123,123])),((37,1),(28,[46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,46,47,47,47,47,47,47,47,47,47,47,47,47,47,47])),((37,2),(30,[24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,25,25,25,25,25,25,25,25,25,25])),((37,3),(30,[15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16])),
    ((38,0),(30,[122,122,122,122,123,123,123,123,123,123,123,123,123,123,123,123,123,123,123,123,123,123])),((38,1),(28,[46,46,46,46,46,46,46,46,46,46,46,46,46,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47])),((38,2),(30,[24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,25,25,25,25,25,25,25,25,25,25,25,25,25,25])),((38,3),(30,[15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16])),
    ((39,0),(30,[117,117,117,117,117,117,117,117,117,117,117,117,117,117,117,117,117,117,117,117,118,118,118,118])),((39,1),(28,[47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,48,48,48,48,48,48,48])),((39,2),(30,[24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25])),((39,3),(30,[15,15,15,15,15,15,15,15,15,15,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16])),
    ((40,0),(30,[118,118,118,118,118,118,118,118,118,118,118,118,118,118,118,118,118,118,118,119,119,119,119,119,119])),((40,1),(28,[47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,47,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48,48])),((40,2),(30,[24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,24,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25,25])),((40,3),(30,[15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,15,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16,16]))
  ]

  fun eccSpec (version, ecIdx) =
    case List.find (fn ((v, e), _) => v = version andalso e = ecIdx) eccSpecTable of
        SOME (_, spec) => spec
      | NONE => raise QR "no ECC spec for version/level"

  (* Alignment-pattern centre coordinates, versions 2..40. *)
  val alignTable : (int * int list) list =
  [
    (2,[6,18]),(3,[6,22]),(4,[6,26]),(5,[6,30]),(6,[6,34]),(7,[6,22,38]),
    (8,[6,24,42]),(9,[6,26,46]),(10,[6,28,50]),(11,[6,30,54]),(12,[6,32,58]),
    (13,[6,34,62]),(14,[6,26,46,66]),(15,[6,26,48,70]),(16,[6,26,50,74]),
    (17,[6,30,54,78]),(18,[6,30,56,82]),(19,[6,30,58,86]),(20,[6,34,62,90]),
    (21,[6,28,50,72,94]),(22,[6,26,50,74,98]),(23,[6,30,54,78,102]),
    (24,[6,28,54,80,106]),(25,[6,32,58,84,110]),(26,[6,30,58,86,114]),
    (27,[6,34,62,90,118]),(28,[6,26,50,74,98,122]),(29,[6,30,54,78,102,126]),
    (30,[6,26,52,78,104,130]),(31,[6,30,56,82,108,134]),(32,[6,34,60,86,112,138]),
    (33,[6,30,58,86,114,142]),(34,[6,34,62,90,118,146]),(35,[6,30,54,78,102,126,150]),
    (36,[6,24,50,76,102,128,154]),(37,[6,28,54,80,106,132,158]),
    (38,[6,32,58,84,110,136,162]),(39,[6,26,54,82,110,138,166]),
    (40,[6,30,58,86,114,142,170])
  ]

  fun alignPositions version =
    if version < 2 then []
    else case List.find (fn (v, _) => v = version) alignTable of
             SOME (_, ps) => ps
           | NONE => raise QR "no alignment positions"

  (* FORMAT_INFO, indexed by (mask + ecFmtOffset). 15-bit values. *)
  val formatInfo = Vector.fromList
    [ 21522,20773,24188,23371,17913,16590,20375,19104,30660,29427,32170,30877,
      26159,25368,27713,26998,5769,5054,7399,6608,1890,597,3340,2107,13663,
      12392,16177,14854,9396,8579,11994,11245 ]

  (* VERSION_INFO, versions 7..40. 18-bit values. *)
  val versionInfo = Vector.fromList
    [ 31892,34236,39577,42195,48118,51042,55367,58893,63784,68472,70749,76311,
      79154,84390,87683,92361,96236,102084,102881,110507,110734,117786,119615,
      126325,127568,133589,136944,141498,145311,150283,152622,158308,161089,
      167017 ]

  (* ===================================================================== *)
  (* Data analysis and the data bit stream.                                 *)
  (* ===================================================================== *)

  datatype mode = Numeric | Alphanumeric | Byte

  val alnumChars = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ $%*+-./:"
  fun alnumVal c =
    let fun loop i =
          if i >= String.size alnumChars then ~1
          else if String.sub (alnumChars, i) = c then i else loop (i + 1)
    in loop 0 end

  fun isDigitC c = c >= #"0" andalso c <= #"9"

  fun chooseMode s =
    if s <> "" andalso List.all isDigitC (String.explode s) then Numeric
    else if s <> "" andalso List.all (fn c => alnumVal c >= 0) (String.explode s)
      then Alphanumeric
    else Byte

  fun modeIndicator Numeric = 1
    | modeIndicator Alphanumeric = 2
    | modeIndicator Byte = 4

  fun versionRange v = if v < 10 then 0 else if v < 27 then 1 else 2

  fun ccBits (Numeric, v) = List.nth ([10,12,14], versionRange v)
    | ccBits (Alphanumeric, v) = List.nth ([9,11,13], versionRange v)
    | ccBits (Byte, v) = List.nth ([8,16,16], versionRange v)

  (* number of bits the payload (excluding mode + char count) occupies *)
  fun dataBitLen (Numeric, n) =
        (n div 3) * 10 + (case n mod 3 of 0 => 0 | 1 => 4 | _ => 7)
    | dataBitLen (Alphanumeric, n) =
        (n div 2) * 11 + (if n mod 2 = 1 then 6 else 0)
    | dataBitLen (Byte, n) = 8 * n

  fun sumList xs = List.foldl (op +) 0 xs

  fun chooseVersion (mode, charCount, payloadBits, ecIdx) =
    let
      fun tryV v =
        if v > 40 then raise QR "data too large for any QR version"
        else
          let
            val total = 4 + ccBits (mode, v) + payloadBits
            val (_, dataCounts) = eccSpec (v, ecIdx)
            val cap = 8 * sumList dataCounts
          in if cap >= total then v else tryV (v + 1) end
    in tryV 1 end

  (* A simple MSB-first bit accumulator. *)
  type bitbuf = { bits : int list ref, count : int ref }
  fun newBuf () : bitbuf = { bits = ref [], count = ref 0 }
  fun pushBit ({ bits, count } : bitbuf) b =
    ( bits := b :: !bits; count := !count + 1 )
  fun emitBits buf (v, len) =
    let fun loop i = if i < 0 then () else (pushBit buf (if getBit (v, i) then 1 else 0); loop (i - 1))
    in loop (len - 1) end
  fun emitZeros buf k = let fun loop i = if i <= 0 then () else (pushBit buf 0; loop (i - 1)) in loop k end
  fun bufCount ({ count, ... } : bitbuf) = !count
  fun bufToList ({ bits, ... } : bitbuf) = List.rev (!bits)

  fun emitPayload buf (Numeric, s) =
        let
          val cs = String.explode s
          fun group [] = ()
            | group (a :: b :: c :: rest) =
                ( emitBits buf
                    ( (ord a - 48) * 100 + (ord b - 48) * 10 + (ord c - 48), 10 )
                ; group rest )
            | group [a, b] =
                emitBits buf ((ord a - 48) * 10 + (ord b - 48), 7)
            | group [a] = emitBits buf (ord a - 48, 4)
        in group cs end
    | emitPayload buf (Alphanumeric, s) =
        let
          val cs = String.explode s
          fun pairs [] = ()
            | pairs (a :: b :: rest) =
                ( emitBits buf (alnumVal a * 45 + alnumVal b, 11); pairs rest )
            | pairs [a] = emitBits buf (alnumVal a, 6)
        in pairs cs end
    | emitPayload buf (Byte, s) =
        List.app (fn c => emitBits buf (ord c, 8)) (String.explode s)

  (* Build the data codewords (length = totalDataCodewords). *)
  fun buildDataCodewords (data, mode, version, ecIdx) =
    let
      val (_, dataCounts) = eccSpec (version, ecIdx)
      val totalDataCW = sumList dataCounts
      val capacity = 8 * totalDataCW
      val buf = newBuf ()
      val () = emitBits buf (modeIndicator mode, 4)
      val charCount = String.size data
      val () = emitBits buf (charCount, ccBits (mode, version))
      val () = emitPayload buf (mode, data)
      (* terminator *)
      val () = emitZeros buf (Int.min (capacity - bufCount buf, 4))
      (* pad to a codeword boundary (segno: 8 - len mod 8, always 1..8) *)
      val () = emitZeros buf (8 - (bufCount buf mod 8))
      (* pad codewords 0xEC / 0x11 alternately *)
      val numPad = capacity div 8 - bufCount buf div 8
      val () =
        let fun loop i =
              if i >= numPad then ()
              else ( emitBits buf (if i mod 2 = 0 then 236 else 17, 8); loop (i + 1) )
        in loop 0 end
      val bits = bufToList buf
      fun pack [] = []
        | pack (b0::b1::b2::b3::b4::b5::b6::b7::rest) =
            (b0*128+b1*64+b2*32+b3*16+b4*8+b5*4+b6*2+b7) :: pack rest
        | pack _ = raise QR "internal: bit stream not byte-aligned"
    in pack bits end

  (* Split into blocks, RS-encode, interleave; returns the final bit sequence
     (data interleaved, then EC interleaved, then remainder bits) as a bool
     array (true = dark). *)
  fun buildPlacementBits (dataCW, version, ecIdx) =
    let
      val (ecPerBlock, dataCounts) = eccSpec (version, ecIdx)
      (* carve dataCW into the blocks *)
      fun carve ([], acc, _) = List.rev acc
        | carve (cnt :: rest, acc, src) =
            let
              fun take (0, xs) = ([], xs)
                | take (k, x :: xs) = let val (a, b) = take (k - 1, xs) in (x :: a, b) end
                | take (_, []) = raise QR "internal: ran out of data codewords"
              val (blk, src') = take (cnt, src)
            in carve (rest, blk :: acc, src') end
      val dataBlocks = carve (dataCounts, [], dataCW)
      val ecBlocks = List.map (fn blk => rsEncode (blk, ecPerBlock)) dataBlocks
      val dataVecs = List.map Vector.fromList dataBlocks
      val ecVecs = List.map Vector.fromList ecBlocks
      val maxData = List.foldl Int.max 0 dataCounts
      (* interleave columns *)
      val out = ref ([] : int list)
      fun emit v = out := v :: !out
      fun colData i =
        if i >= maxData then ()
        else ( List.app (fn bv => if i < Vector.length bv then emit (Vector.sub (bv, i)) else ())
                 dataVecs
             ; colData (i + 1) )
      val () = colData 0
      fun colEc i =
        if i >= ecPerBlock then ()
        else ( List.app (fn bv => emit (Vector.sub (bv, i))) ecVecs; colEc (i + 1) )
      val () = colEc 0
      val codewordSeq = List.rev (!out)
      (* remainder bits *)
      val remainder =
        if List.exists (fn v => v = version) [2,3,4,5,6] then 7
        else if List.exists (fn v => v = version)
                  [14,15,16,17,18,19,20,28,29,30,31,32,33,34] then 3
        else if List.exists (fn v => v = version) [21,22,23,24,25,26,27] then 4
        else 0
      val nBits = List.length codewordSeq * 8 + remainder
      val arr = Array.array (nBits, false)
      val idx = ref 0
      val () =
        List.app
          (fn cw =>
             let fun loop k =
                   if k < 0 then ()
                   else ( Array.update (arr, !idx, getBit (cw, k)); idx := !idx + 1; loop (k - 1) )
             in loop 7 end)
          codewordSeq
    in arr end

  (* ===================================================================== *)
  (* Matrix construction.                                                   *)
  (* ===================================================================== *)

  type matrix = bool array array
  type symbol = { version : int, ec : ecLevel, mask : int, modules : matrix }

  fun mkGrid n = Array.tabulate (n, fn _ => Array.array (n, false))
  fun gset (g, r, c, b) = Array.update (Array.sub (g, r), c, b)
  fun gget (g, r, c) = Array.sub (Array.sub (g, r), c)

  (* The 9x9 finder + separator pattern (true = dark). *)
  val finderPat =
    Vector.fromList (List.map (fn s => Vector.fromList (List.map (fn c => c = #"1") (String.explode s)))
      [ "000000000",
        "011111110",
        "010000010",
        "010111010",
        "010111010",
        "010111010",
        "010000010",
        "011111110",
        "000000000" ])
  fun finderAt (r, c) = Vector.sub (Vector.sub (finderPat, r), c)

  val alignPat =
    Vector.fromList (List.map (fn s => Vector.fromList (List.map (fn c => c = #"1") (String.explode s)))
      [ "11111", "10001", "10101", "10001", "11111" ])
  fun alignAt (r, c) = Vector.sub (Vector.sub (alignPat, r), c)

  (* Build the function patterns into `mods` and mark `func`. *)
  fun buildFunctionPatterns (mods, func, version, n) =
    let
      fun mark (r, c, b) = ( gset (func, r, c, true); gset (mods, r, c, b) )

      (* reserve version-info areas (version >= 7) *)
      val () =
        if n > 41 then
          let fun loop i =
            if i >= 6 then ()
            else ( mark (i, n - 11, false); mark (i, n - 10, false); mark (i, n - 9, false)
                 ; mark (n - 11, i, false); mark (n - 10, i, false); mark (n - 9, i, false)
                 ; loop (i + 1) )
          in loop 0 end
        else ()

      (* reserve format-info areas *)
      val () =
        let fun loop i =
          if i > 8 then ()
          else ( mark (i, 8, false); mark (8, i, false)
               ; if i > 0 then ( mark (n - i, 8, false); mark (8, n - i, false) ) else ()
               ; loop (i + 1) )
        in loop 0 end

      (* timing patterns (between the finders on row 6 / col 6) *)
      val () =
        let fun loop i =
          if i > n - 9 then ()
          else ( mark (i, 6, i mod 2 = 0); mark (6, i, i mod 2 = 0); loop (i + 1) )
        in loop 8 end

      (* finder patterns + separators *)
      val () =
        let
          val corners = [ (0, 0, 1, 1), (0, n - 8, 1, 0), (n - 8, 0, 0, 1) ]
          fun place (i0, j0, off, sep) =
            let fun rloop r =
              if r >= 8 then ()
              else ( let fun cloop c =
                       if c >= 8 then ()
                       else ( mark (i0 + r, j0 + c, finderAt (off + r, sep + c)); cloop (c + 1) )
                     in cloop 0 end
                   ; rloop (r + 1) )
            in rloop 0 end
        in List.app place corners end

      (* alignment patterns *)
      val () =
        let
          val ps = alignPositions version
        in
          if null ps then ()
          else
            let
              val minP = hd ps
              val maxP = List.last ps
              fun isFinderCorner (x, y) =
                (x = minP andalso y = minP) orelse (x = minP andalso y = maxP)
                orelse (x = maxP andalso y = minP)
              fun placeOne (x, y) =
                if isFinderCorner (x, y) then ()
                else
                  let
                    val i0 = x - 2 and j0 = y - 2
                    fun rloop r =
                      if r >= 5 then ()
                      else ( let fun cloop c =
                               if c >= 5 then ()
                               else ( mark (i0 + r, j0 + c, alignAt (r, c)); cloop (c + 1) )
                             in cloop 0 end
                           ; rloop (r + 1) )
                  in rloop 0 end
            in
              List.app (fn x => List.app (fn y => placeOne (x, y)) ps) ps
            end
        end
    in () end

  (* place the data/EC bit stream in the encoding region (zig-zag). *)
  fun placeCodewords (mods, func, bits, n) =
    let
      val len = Array.length bits
      val idx = ref 0
      fun rightLoop right =
        if right <= 0 then ()
        else
          let
            val right' = if right <= 6 then right - 1 else right
            fun vloop vert =
              if vert >= n then ()
              else
                ( let fun zloop z =
                    if z >= 2 then ()
                    else
                      let
                        val j = right' - z
                        val up0 = bitSet2 right'
                        val upwards = up0 <> (j < 6)
                        val i = if upwards then n - 1 - vert else vert
                      in
                        ( if not (gget (func, i, j)) andalso !idx < len then
                            ( gset (mods, i, j, Array.sub (bits, !idx)); idx := !idx + 1 )
                          else ()
                        ; zloop (z + 1) )
                      end
                  in zloop 0 end
                ; vloop (vert + 1) )
          in ( vloop 0; rightLoop (right - 2) ) end
    in rightLoop (n - 1) end

  fun maskBit 0 (i, j) = (i + j) mod 2 = 0
    | maskBit 1 (i, j) = i mod 2 = 0
    | maskBit 2 (i, j) = j mod 3 = 0
    | maskBit 3 (i, j) = (i + j) mod 3 = 0
    | maskBit 4 (i, j) = ((i div 2) + (j div 3)) mod 2 = 0
    | maskBit 5 (i, j) = let val t = i * j in (t mod 2) + (t mod 3) = 0 end
    | maskBit 6 (i, j) = let val t = i * j in ((t mod 2) + (t mod 3)) mod 2 = 0 end
    | maskBit 7 (i, j) = (((i + j) mod 2) + ((i * j) mod 3)) mod 2 = 0
    | maskBit _ _ = false

  (* ===================================================================== *)
  (* Penalty scoring (ISO/IEC 18004 7.8.3 / segno mask_scores).             *)
  (* ===================================================================== *)

  fun size (m : matrix) =
    let val n = Array.length m
    in
      if n = 0 then raise QR "empty matrix"
      else ( Array.app (fn r => if Array.length r <> n then raise QR "non-square matrix" else ()) m
           ; n )
    end

  (* N1 contribution of a single row/column sequence. *)
  fun n1OfSeq seq =
    let
      val len = Array.length seq
      fun loop (j, prev, run, acc) =
        if j >= len then (if run >= 5 then acc + (run - 2) else acc)
        else
          let val cur = Array.sub (seq, j)
          in
            if j > 0 andalso cur = prev then loop (j + 1, cur, run + 1, acc)
            else
              let val acc' = if run >= 5 then acc + (run - 2) else acc
              in loop (j + 1, cur, 1, acc') end
          end
    in loop (0, false, 0, 0) end

  (* N3: count 1:1:3:1:1 finder-like occurrences in a sequence. *)
  fun n3OfSeq seq =
    let
      val qr = Array.length seq
      fun get i = Array.sub (seq, i)
      fun matchAt idx =
        idx + 7 <= qr
        andalso get idx andalso not (get (idx + 1)) andalso get (idx + 2)
        andalso get (idx + 3) andalso get (idx + 4) andalso not (get (idx + 5))
        andalso get (idx + 6)
      fun find from =
        if from + 7 > qr then ~1
        else if matchAt from then from else find (from + 1)
      fun anyDark (lo, hi) =
        let
          val a = Int.max (lo, 0)
          val b = Int.min (hi, qr)
          fun loop k = k < b andalso (get k orelse loop (k + 1))
        in loop a end
      fun loop (idx, acc) =
        if idx = ~1 then acc
        else
          let val offset0 = idx + 7
          in
            if idx = 0 orelse idx = qr - 7
               orelse not (anyDark (idx - 4, idx))
               orelse not (anyDark (offset0, offset0 + 4))
            then loop (find offset0, acc + 40)
            else loop (find (idx + 4), acc)
          end
    in loop (find 0, 0) end

  fun penalty (m : matrix) =
    let
      val n = size m
      fun row i = Array.sub (m, i)
      val col = fn j => Array.tabulate (n, fn i => gget (m, i, j))
      (* N1 *)
      val n1 =
        let
          fun loop (i, acc) =
            if i >= n then acc
            else loop (i + 1, acc + n1OfSeq (row i) + n1OfSeq (col i))
        in loop (0, 0) end
      (* N2: 2x2 monochrome blocks *)
      val n2 =
        let
          fun loopI (i, acc) =
            if i >= n - 1 then acc
            else
              let
                fun loopJ (j, a) =
                  if j >= n - 1 then a
                  else
                    let
                      val v = gget (m, i, j)
                    in
                      if v = gget (m, i, j + 1) andalso v = gget (m, i + 1, j)
                         andalso v = gget (m, i + 1, j + 1)
                      then loopJ (j + 1, a + 3)
                      else loopJ (j + 1, a)
                    end
              in loopI (i + 1, loopJ (0, acc)) end
        in loopI (0, 0) end
      (* N3 *)
      val n3 =
        let
          fun loop (i, acc) =
            if i >= n then acc
            else loop (i + 1, acc + n3OfSeq (row i) + n3OfSeq (col i))
        in loop (0, 0) end
      (* N4: proportion of dark modules *)
      val dark =
        let
          fun loop (i, acc) =
            if i >= n then acc
            else loop (i + 1, acc + Array.foldl (fn (b, a) => if b then a + 1 else a) 0 (row i))
        in loop (0, 0) end
      val total = n * n
      val n4 = 10 * (abs (100 * dark - 50 * total) div (5 * total))
    in n1 + n2 + n3 + n4 end

  (* score a candidate matrix without format/version info (mask selection). *)
  fun scoreCandidate (mods, func, n, m) =
    let
      val cand =
        Array.tabulate (n, fn r =>
          Array.tabulate (n, fn c =>
            let val v = gget (mods, r, c)
            in if not (gget (func, r, c)) andalso maskBit m (r, c) then not v else v end))
    in penalty cand end

  fun chooseMask (mods, func, n) =
    let
      fun loop (m, bestM, bestS) =
        if m > 7 then bestM
        else
          let val s = scoreCandidate (mods, func, n, m)
          in if s < bestS then loop (m + 1, m, s) else loop (m + 1, bestM, bestS) end
    in loop (1, 0, scoreCandidate (mods, func, n, 0)) end

  fun applyMask (mods, func, m, n) =
    let
      fun loopI i =
        if i >= n then ()
        else
          ( let fun loopJ j =
              if j >= n then ()
              else ( if not (gget (func, i, j)) andalso maskBit m (i, j)
                     then gset (mods, i, j, not (gget (mods, i, j))) else ()
                   ; loopJ (j + 1) )
            in loopJ 0 end
          ; loopI (i + 1) )
    in loopI 0 end

  fun addFormatInfo (mods, version, ec, mask, n) =
    let
      val fi = Vector.sub (formatInfo, mask + ecFmtOffset ec)
      fun bit k = getBit (fi, k)
      val voffset = ref 0
      val hoffset = ref 0
      fun setM (r, c, b) = gset (mods, r, c, b)
      fun loop i =
        if i >= 8 then ()
        else
          let
            val vbit = bit i
            val hbit = bit (14 - i)
          in
            ( if i = 6 then ( voffset := !voffset + 1; hoffset := 1 ) else ()
            ; setM (i + !voffset, 8, vbit)
            ; setM (8, i + !hoffset, hbit)
            ; setM (n - 1 - i, 8, hbit)
            ; setM (8, n - 1 - i, vbit)
            ; loop (i + 1) )
          end
    in ( loop 0; setM (n - 8, 8, true) ) end

  fun addVersionInfo (mods, version, n) =
    if version < 7 then ()
    else
      let
        val vi = Vector.sub (versionInfo, version - 7)
        fun bit k = getBit (vi, k)
        fun setM (r, c, b) = gset (mods, r, c, b)
        fun loop i =
          if i >= 6 then ()
          else
            let
              val b1 = bit (i * 3)
              val b2 = bit (i * 3 + 1)
              val b3 = bit (i * 3 + 2)
            in
              ( setM (n - 11, i, b1); setM (n - 10, i, b2); setM (n - 9, i, b3)
              ; setM (i, n - 11, b1); setM (i, n - 10, b2); setM (i, n - 9, b3)
              ; loop (i + 1) )
            end
      in loop 0 end

  (* ===================================================================== *)
  (* Top-level encode.                                                      *)
  (* ===================================================================== *)

  fun encodeSymbol { data, ec } =
    let
      val ecIdx = ecIndex ec
      val mode = chooseMode data
      val payloadBits = dataBitLen (mode, String.size data)
      val version = chooseVersion (mode, String.size data, payloadBits, ecIdx)
      val n = 4 * version + 17
      val dataCW = buildDataCodewords (data, mode, version, ecIdx)
      val placeBits = buildPlacementBits (dataCW, version, ecIdx)
      val mods = mkGrid n
      val func = mkGrid n
      val () = buildFunctionPatterns (mods, func, version, n)
      val () = placeCodewords (mods, func, placeBits, n)
      val mask = chooseMask (mods, func, n)
      val () = applyMask (mods, func, mask, n)
      val () = addFormatInfo (mods, version, ec, mask, n)
      val () = addVersionInfo (mods, version, n)
    in { version = version, ec = ec, mask = mask, modules = mods } end

  fun encode { data, ec } = #modules (encodeSymbol { data = data, ec = ec })

  (* ===================================================================== *)
  (* Rendering.                                                             *)
  (* ===================================================================== *)

  fun toImage { scale, quiet } (m : matrix) =
    let
      val () = if scale <= 0 then raise QR "toImage: scale must be positive" else ()
      val () = if quiet < 0 then raise QR "toImage: quiet must be non-negative" else ()
      val n = size m
      val side = (n + 2 * quiet) * scale
      val data = Word8Array.array (4 * side * side, 0w255)
      fun blacken (py, px) =
        let val base = 4 * (py * side + px)
        in ( Word8Array.update (data, base, 0w0)
           ; Word8Array.update (data, base + 1, 0w0)
           ; Word8Array.update (data, base + 2, 0w0) )
        end
      fun cell (i, j) =
        if gget (m, i, j) then
          let
            val y0 = (quiet + i) * scale
            val x0 = (quiet + j) * scale
            fun dy yy =
              if yy >= scale then ()
              else ( let fun dx xx =
                       if xx >= scale then ()
                       else ( blacken (y0 + yy, x0 + xx); dx (xx + 1) )
                     in dx 0 end
                   ; dy (yy + 1) )
          in dy 0 end
        else ()
      fun loopI i =
        if i >= n then ()
        else ( let fun loopJ j = if j >= n then () else ( cell (i, j); loopJ (j + 1) )
               in loopJ 0 end
             ; loopI (i + 1) )
      val () = loopI 0
    in
      { width = side, height = side, data = Word8Array.vector data } : Image.image
    end
end
