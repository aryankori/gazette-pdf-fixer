(* Problems inside a PDF must be reported, not dropped. The synthetic page
   here has a font that camlpdf cannot read (a Type0 font with no
   descendant font) and a form XObject that is not a stream. *)

open Gazette

let build path =
  let pdf = Pdf.empty () in
  let broken_font =
    Pdf.addobj pdf
      (Pdf.Dictionary
         [ ("/Type", Pdf.Name "/Font"); ("/Subtype", Pdf.Name "/Type0"); ("/BaseFont", Pdf.Name "/Broken") ])
  in
  let helv =
    Pdf.addobj pdf
      (Pdf.Dictionary
         [ ("/Type", Pdf.Name "/Font"); ("/Subtype", Pdf.Name "/Type1"); ("/BaseFont", Pdf.Name "/Helvetica") ])
  in
  let form = Pdf.addobj pdf (Pdf.Dictionary [ ("/Type", Pdf.Name "/XObject"); ("/Subtype", Pdf.Name "/Form") ]) in
  let ops =
    Pdfops.
      [ Op_BT; Op_Tf ("/F1", 10.); Op_Td (50., 700.); Op_Tj "lost text"; Op_ET;
        Op_BT; Op_Tf ("/F1", 10.); Op_Td (50., 680.); Op_Tj "more lost text"; Op_ET;
        Op_BT; Op_Tf ("/F2", 10.); Op_Td (50., 660.); Op_Tj "kept text"; Op_ET;
        Op_Do "/X1" ]
  in
  let page =
    { (Pdfpage.blankpage Pdfpaper.a4) with
      content = [ Pdfops.stream_of_ops ops ];
      resources =
        Pdf.Dictionary
          [ ("/Font", Pdf.Dictionary [ ("/F1", Pdf.Indirect broken_font); ("/F2", Pdf.Indirect helv) ]);
            ("/XObject", Pdf.Dictionary [ ("/X1", Pdf.Indirect form) ]) ] }
  in
  let pdf, root = Pdfpage.add_pagetree [ page ] pdf in
  let pdf = Pdfpage.add_root root [] pdf in
  Pdfwrite.pdf_to_file pdf path

let%expect_test "unreadable font and form are reported" =
  let path = Filename.temp_file "gazette" ".pdf" in
  build path;
  let r = Fixer.process path in
  Sys.remove path;
  print_string (Fixer.text_of_result r);
  let json = Fixer.json_of_result r ~csv_names:(fun _ _ -> "") in
  let open Yojson.Safe.Util in
  Printf.printf "warning_count: %s\n" (Yojson.Safe.to_string (member "warning_count" json));
  List.iter
    (fun p ->
      match member "warnings" p with
      | `List ws ->
          List.iter
            (fun w ->
              Printf.printf "page %d: %s %s x%d\n" (to_int (member "page" p))
                (to_string (member "where" w)) (to_string (member "subject" w)) (to_int (member "count" w)))
            ws
      | other -> Printf.printf "page %d warnings: %s\n" (to_int (member "page" p)) (Yojson.Safe.to_string other))
    (to_list (member "pages" json));
  [%expect {|
    ===== page 1 =====
    kept text

    warning_count: 2
    page 1: font /F1 x2
    page 1: form /X1 x1
    |}]
