(* sml-qrcode demo: encodes the project URL into a QR symbol and renders it to
   a scannable PNG (8x scale, 4-module quiet zone) -> assets/qrcode.png. The
   matrix is produced entirely by the pure-SML Reed-Solomon + masking pipeline;
   rendering uses the vendored sml-image PNG encoder. *)

val url = "https://github.com/sjqtentacles/sml-qrcode"

val sym = QrCode.encodeSymbol { data = url, ec = QrCode.Q }
val img = QrCode.toImage { scale = 8, quiet = 4 } (#modules sym)

val () =
  let
    val os = BinIO.openOut "assets/qrcode.png"
  in
    BinIO.output (os, Image.encodePng img);
    BinIO.closeOut os;
    print ("wrote assets/qrcode.png  (\"" ^ url ^ "\"  version "
           ^ Int.toString (#version sym) ^ ", EC Q, mask "
           ^ Int.toString (#mask sym) ^ ", "
           ^ Int.toString (QrCode.size (#modules sym)) ^ "x"
           ^ Int.toString (QrCode.size (#modules sym)) ^ " modules)\n")
  end
