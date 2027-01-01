(* The PDF may come from anyone. These tests feed text and page content that
   tries to harm the reader's computer. *)

open Gazette

let%expect_test "cells that a spreadsheet would run are written as text" =
  List.iter
    (fun s -> Printf.printf "%-28s -> %s\n" s (Fixer.csv_field s))
    [ "=1+1"; "=HYPERLINK(\"http://x\",\"y\")"; "@SUM(A1)"; "+cmd|' /C calc'!A0"; "-cmd|' /C calc'!A0";
      "-5"; "+91 755 12345"; "-1,50,000.00"; "-"; "="; "a=b"; "भारत"; "" ];
  [%expect {|
    =1+1                         -> '=1+1
    =HYPERLINK("http://x","y")   -> "'=HYPERLINK(""http://x"",""y"")"
    @SUM(A1)                     -> '@SUM(A1)
    +cmd|' /C calc'!A0           -> '+cmd|' /C calc'!A0
    -cmd|' /C calc'!A0           -> '-cmd|' /C calc'!A0
    -5                           -> -5
    +91 755 12345                -> +91 755 12345
    -1,50,000.00                 -> "-1,50,000.00"
    -                            -> -
    =                            -> =
    a=b                          -> a=b
    भारत                 -> भारत
                                 ->
    |}]

(* One form that draws itself [n] times: without a limit on the total this
   asks for about n ^ 8 form runs. *)
let build_self_drawing n path =
  let pdf = Pdf.empty () in
  let form = Pdf.addobj pdf Pdf.Null in
  let xobjects = Pdf.Dictionary [ ("/XObject", Pdf.Dictionary [ ("/X1", Pdf.Indirect form) ]) ] in
  let draw = List.init n (fun _ -> Pdfops.Op_Do "/X1") in
  (match Pdfops.stream_of_ops draw with
  | Pdf.Stream ({ contents = Pdf.Dictionary d, data } as s) ->
      s := (Pdf.Dictionary
              ([ ("/Type", Pdf.Name "/XObject"); ("/Subtype", Pdf.Name "/Form"); ("/Resources", xobjects);
                 ("/BBox", Pdf.Array Pdf.[ Integer 0; Integer 0; Integer 9; Integer 9 ]) ] @ d), data);
      Pdf.addobj_given_num pdf (form, Pdf.Stream s)
  | _ -> assert false);
  let page =
    { (Pdfpage.blankpage Pdfpaper.a4) with content = [ Pdfops.stream_of_ops draw ]; resources = xobjects }
  in
  let pdf, root = Pdfpage.add_pagetree [ page ] pdf in
  let pdf = Pdfpage.add_root root [] pdf in
  Pdfwrite.pdf_to_file pdf path

let%expect_test "a form that draws itself is cut off and reported" =
  let path = Filename.temp_file "gazette" ".pdf" in
  build_self_drawing 20 path;
  let pages = Extract.pages_of_file path in
  Sys.remove path;
  List.iter
    (fun (p : Extract.page) ->
      List.iter (fun (w : Extract.warning) -> Printf.printf "%s %s: %s\n" w.where w.subject w.message) p.warnings)
    pages;
  [%expect {| form page: more than 5000 forms on one page; the rest were skipped |}]
