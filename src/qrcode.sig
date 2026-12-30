(* qrcode.sig

   Pure-Standard-ML QR Code (model 2) generator, conforming to ISO/IEC 18004.

   The pipeline is implemented from scratch with no FFI and no nondeterminism:

     1. data analysis  - pick the most compact single segment mode
                         (numeric / alphanumeric / byte) that covers the input,
                         then the smallest version that fits at the chosen EC
                         level (versions 1..40);
     2. bit stream     - mode indicator, character-count indicator, payload,
                         terminator and pad codewords;
     3. error coding   - Reed-Solomon over GF(256) (primitive polynomial 0x11d),
                         data split into the standard EC blocks and the data /
                         EC codewords interleaved per ISO/IEC 18004 7.6;
     4. matrix layout  - finder/timing/alignment patterns, format & version
                         information, zig-zag codeword placement;
     5. data masking   - all 8 mask patterns are applied to the encoding region
                         and the one with the lowest penalty score (N1..N4) is
                         selected (ISO/IEC 18004 7.8.3).

   Everything is total and deterministic, byte-identical across MLton and
   Poly/ML. Inputs that cannot be encoded (e.g. too long for version 40 at the
   requested EC level) raise `QR`. *)

signature QRCODE =
sig
  exception QR of string

  (* Error-correction level (recovery capacity ~7/15/25/30%). *)
  datatype ecLevel = L | M | Q | H

  (* ---- Galois field GF(256) with primitive polynomial x^8+x^4+x^3+x^2+1
          (0x11d), generator alpha = 2. All arguments are field elements
          0..255. ---- *)
  structure Gf :
  sig
    val add : int * int -> int    (* field addition / subtraction = bitwise xor *)
    val mul : int * int -> int    (* field multiplication *)
    val exp : int -> int          (* antilog: alpha^n, n taken mod 255 *)
    val log : int -> int          (* discrete log base alpha; `log 0` raises QR *)
    val pow : int * int -> int    (* x^k *)
    val inv : int -> int          (* multiplicative inverse; `inv 0` raises QR *)
  end

  (* Reed-Solomon generator polynomial for `ecLen` error-correction codewords,
     returned as its coefficients in alpha-EXPONENT form, EXCLUDING the leading
     (alpha^0) term; the result has length `ecLen`. This matches the standard
     QR generator-polynomial table. `rsGeneratorExp 0` is []; a negative
     `ecLen` raises `QR`. *)
  val rsGeneratorExp : int -> int list

  (* Reed-Solomon error-correction codewords for the given data codewords.
     `rsEncode (data, ecLen)` returns exactly `ecLen` codewords (each 0..255).
     Data codewords must be field elements (0..255). A negative `ecLen`
     raises `QR`. *)
  val rsEncode : int list * int -> int list

  (* A QR symbol module matrix: row-major, `m sub i sub j`, true = dark. *)
  type matrix = bool array array

  (* A fully encoded symbol with the auto-selected version and data-mask
     pattern (0..7) exposed alongside the modules. *)
  type symbol = { version : int, ec : ecLevel, mask : int, modules : matrix }

  val encodeSymbol : { data : string, ec : ecLevel } -> symbol

  (* The QR module matrix for `data` at the requested EC level. *)
  val encode : { data : string, ec : ecLevel } -> bool array array

  (* Modules per side of a square matrix (raises `QR` if not square/empty). *)
  val size : matrix -> int

  (* Total data-masking penalty score (N1+N2+N3+N4) for a finished matrix,
     per ISO/IEC 18004 Table 11. Used internally for mask selection. *)
  val penalty : matrix -> int

  (* Render the matrix into an sml-image RGBA8 image: every module becomes a
     `scale` x `scale` block of pixels, surrounded by a quiet zone of `quiet`
     modules. Dark modules are black (opaque), light modules and the quiet zone
     are white (opaque). `scale` and `quiet` must be non-negative; `scale` must
     be positive or `QR` is raised. *)
  val toImage : { scale : int, quiet : int } -> bool array array -> Image.image
end
