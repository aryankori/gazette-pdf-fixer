(* End-to-end test on a synthetic PDF built here, so no real document is
   ever needed as a fixture. The page has:
   - a 2 x 3 ruled table whose cells are in a font named KrutiDev010,
     with a merged header cell spanning two columns;
   - a heading in a font with a meaningless name (F9) whose text is Kruti
     Dev, which must be found from its content;
   - an English line in Helvetica, which must be left alone. *)

open Gazette

let simple_font basefont =
  Pdf.Dictionary
    [ ("/Type", Pdf.Name "/Font"); ("/Subtype", Pdf.Name "/TrueType");
      ("/BaseFont", Pdf.Name basefont); ("/Encoding", Pdf.Name "/WinAnsiEncoding");
      ("/FirstChar", Pdf.Integer 32); ("/LastChar", Pdf.Integer 255);
      ("/Widths", Pdf.Array (List.init 224 (fun _ -> Pdf.Integer 500))) ]

let text font size x y s = Pdfops.[ Op_BT; Op_Tf (font, size); Op_Td (x, y); Op_Tj s; Op_ET ]
let line x0 y0 x1 y1 = Pdfops.[ Op_m (x0, y0); Op_l (x1, y1); Op_S ]

let build path =
  let pdf = Pdf.empty () in
  let kruti = Pdf.addobj pdf (simple_font "/ABCDEF+KrutiDev010") in
  let anon = Pdf.addobj pdf (simple_font "/F9") in
  let helv =
    Pdf.addobj pdf
      (Pdf.Dictionary
         [ ("/Type", Pdf.Name "/Font"); ("/Subtype", Pdf.Name "/Type1"); ("/BaseFont", Pdf.Name "/Helvetica") ])
  in
  let ops =
    text "/F2" 14. 50. 760. "ftyk dk;kZy; fu;e iqfLrdk ,oa ifji=ksa dk laxzg"
    @ text "/F3" 10. 50. 740. "Annexure A: list of rows"
    (* rules: rows at 720, 700, 680, 660; columns at 50, 150, 250, 350 *)
    @ List.concat_map (fun y -> line 50. y 350. y) [ 720.; 680.; 660. ]
    @ line 150. 700. 350. 700.  (* no rule under the first column: rows 1-2 merge there *)
    @ line 50. 660. 50. 720. @ line 350. 660. 350. 720.
    @ line 150. 660. 150. 720.
    @ line 250. 660. 250. 700.  (* columns 2-3 merge in the header row *)
    @ text "/F1" 10. 55. 705. "uke"
    @ text "/F1" 10. 155. 705. "fooj.k"
    @ text "/F1" 10. 155. 685. "la[;k"
    @ text "/F1" 10. 255. 685. "?ku ehVj"
    @ text "/F1" 10. 55. 665. "Hkkjr"
    @ text "/F1" 10. 155. 665. "42"
    @ text "/F1" 10. 255. 665. "1]50]000@&"
    (* 0xB2 has no Kruti Dev mapping: it must show up as passed through *)
    @ text "/F2" 10. 50. 620. "dher \xB2 500"
  in
  let page =
    { (Pdfpage.blankpage Pdfpaper.a4) with
      content = [ Pdfops.stream_of_ops ops ];
      resources =
        Pdf.Dictionary
          [ ("/Font", Pdf.Dictionary [ ("/F1", Pdf.Indirect kruti); ("/F2", Pdf.Indirect anon); ("/F3", Pdf.Indirect helv) ]) ] }
  in
  let pdf, root = Pdfpage.add_pagetree [ page ] pdf in
  let pdf = Pdfpage.add_root root [] pdf in
  Pdfwrite.pdf_to_file pdf path

let%expect_test "synthetic page: fonts, text and table" =
  let path = Filename.temp_file "gazette" ".pdf" in
  build path;
  let r = Fixer.process path in
  List.iter (fun (f : Fixer.font_report) -> Printf.printf "%s: %s\n" f.name (Legacy.describe f.decision)) r.fonts;
  print_string (Fixer.text_of_result r);
  List.iter
    (fun (p : Fixer.page_result) ->
      List.iter
        (fun (t : Layout.table) ->
          let csv = Fixer.csv_of_table t in
          print_string (String.sub csv 3 (String.length csv - 3)))
        p.tables)
    r.pages;
  Sys.remove path;
  let json = Fixer.json_of_result r ~csv_names:(fun _ _ -> "") in
  let open Yojson.Safe.Util in
  List.iter
    (fun f ->
      Printf.printf "%s: unmapped %s %s\n" (to_string (member "name" f))
        (Yojson.Safe.to_string (member "unmapped_chars" f))
        (Yojson.Safe.to_string (member "unmapped" f)))
    (to_list (member "fonts" json));
  [%expect {|
    F9: kruti-dev-010 (content: k is 15% of 39 letters)
    Helvetica: latin (too little text to tell (19 letters))
    KrutiDev010: kruti-dev-010 (font name)
    ===== page 1 =====
    जिला कार्यालय नियम पुस्तिका एवं परिपत्रों का संग्रह
    Annexure A: list of rows
    नाम	विवरण
    संख्या	घन मीटर
    भारत	42	1,50,000/-
    कीमत ² 500

    नाम,विवरण,
    ,संख्या,घन मीटर
    भारत,42,"1,50,000/-"
    F9: unmapped 1 {"²":1}
    Helvetica: unmapped null null
    KrutiDev010: unmapped 0 {}
    |}]


(* Kruti Dev 010 and 040 draw opposite letters on the curly quotes, so the
   same bytes must give different text depending on the font's name. *)
let%expect_test "curly quotes follow the font they are set in" =
  let path = Filename.temp_file "gazette" ".pdf" in
  let pdf = Pdf.empty () in
  let f1 = Pdf.addobj pdf (simple_font "/ABCDEF+KrutiDev010") in
  let f2 = Pdf.addobj pdf (simple_font "/ABCDEF+KrutiDev040Wide") in
  let ops =
    text "/F1" 10. 50. 700. "dks\x92k f\x93k{kk"
    @ text "/F2" 10. 50. 650. "izns\x92k \x91kklu izsf\x94kr fo'ks\"k"
  in
  let page =
    { (Pdfpage.blankpage Pdfpaper.a4) with
      content = [ Pdfops.stream_of_ops ops ];
      resources =
        Pdf.Dictionary [ ("/Font", Pdf.Dictionary [ ("/F1", Pdf.Indirect f1); ("/F2", Pdf.Indirect f2) ]) ] }
  in
  let pdf, root = Pdfpage.add_pagetree [ page ] pdf in
  Pdfwrite.pdf_to_file (Pdfpage.add_root root [] pdf) path;
  let r = Fixer.process path in
  Sys.remove path;
  print_string (Fixer.text_of_result r);
  List.iter (fun (f : Fixer.font_report) -> print_endline f.sample_unicode) r.fonts;
  [%expect {|
    ===== page 1 =====
    कोष शिक्षा
    प्रदेश शासन प्रेषित विशेष

    कोष शिक्षा
    प्रदेश शासन प्रेषित विशेष
    |}]
