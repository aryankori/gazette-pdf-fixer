(* Writing output: nested output folders, and PDFs that share a file name. *)

open Gazette

let rec rm_rf p =
  if Sys.is_directory p then begin
    Array.iter (fun n -> rm_rf (Filename.concat p n)) (Sys.readdir p);
    Sys.rmdir p
  end
  else Sys.remove p

let listing dir = Sys.readdir dir |> Array.to_list |> List.sort compare |> List.iter print_endline

let%expect_test "output folder is created with its parents" =
  let tmp = Filename.temp_dir "gazette" "" in
  let pdf = Filename.concat tmp "report.pdf" in
  Test_pipeline.build pdf;
  let outdir = Filename.concat (Filename.concat tmp "out") "nested" in
  (try ignore (Fixer.write (Fixer.process pdf) ~outdir) with Sys_error _ -> print_endline "Sys_error");
  if Sys.file_exists outdir then listing outdir else print_endline "no output folder";
  rm_rf tmp;
  [%expect {|
    report.report.json
    report.txt
    report_p1_t1.csv
    |}]

let%expect_test "PDFs with the same file name get distinct output names" =
  let paths = [ "a/x.pdf"; "b/X.pdf"; "c/y.pdf"; "p/a/x.pdf"; "d/a_x.pdf" ] in
  List.iter2 (Printf.printf "%-10s -> %s\n") paths (Fixer.output_stems paths);
  [%expect {|
    a/x.pdf    -> a_x
    b/X.pdf    -> b_X
    c/y.pdf    -> y
    p/a/x.pdf  -> a_x_2
    d/a_x.pdf  -> a_x_3
    |}];
  let tmp = Filename.temp_dir "gazette" "" in
  let outdir = Filename.concat tmp "out" in
  let pdfs =
    List.map
      (fun d ->
        let dir = Filename.concat tmp d in
        Sys.mkdir dir 0o755;
        let p = Filename.concat dir "report.pdf" in
        Test_pipeline.build p;
        p)
      [ "jan"; "feb" ]
  in
  List.iter2 (fun p stem -> ignore (Fixer.write ~stem (Fixer.process p) ~outdir)) pdfs (Fixer.output_stems pdfs);
  listing outdir;
  rm_rf tmp;
  [%expect {|
    feb_report.report.json
    feb_report.txt
    feb_report_p1_t1.csv
    jan_report.report.json
    jan_report.txt
    jan_report_p1_t1.csv
    |}]