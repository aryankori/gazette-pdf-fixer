open Cmdliner
open Gazette

let legacy_arg =
  Arg.(value & opt_all string [] & info [ "legacy" ] ~docv:"FONT"
         ~doc:"Treat the font named $(docv) (as shown by $(b,fonts)) as Kruti Dev 010, whatever its text looks like. Repeatable.")

let latin_arg =
  Arg.(value & opt_all string [] & info [ "not-legacy" ] ~docv:"FONT"
         ~doc:"Never convert text in the font named $(docv). Repeatable.")

let files_arg = Arg.(non_empty & pos_all file [] & info [] ~docv:"PDF")

let fail_on path f =
  try f () with e ->
    Printf.eprintf "%s: %s\n%!" path (Printexc.to_string e);
    false

let fix files outdir force_legacy force_latin =
  let stems = Fixer.output_stems files in
  let ok =
    List.for_all Fun.id
      (List.map2
         (fun path stem ->
           fail_on path (fun () ->
               let r = Fixer.process ~force_legacy ~force_latin path in
               if stem <> Fixer.base_stem path then
                 Printf.printf "%s: another input has the same name, writing it as %s\n" path stem;
               let written = Fixer.write ~stem r ~outdir in
               let tables = List.fold_left (fun n (p : Fixer.page_result) -> n + List.length p.tables) 0 r.pages in
               let scanned = List.filter (fun (p : Fixer.page_result) -> p.runs = 0 && p.images > 0) r.pages in
               let legacy = List.filter (fun (f : Fixer.font_report) -> Legacy.is_kruti f.decision) r.fonts in
               let warnings = Fixer.warning_count r in
               Printf.printf "%s: %d pages, %d legacy font(s) converted, %d table(s)%s%s\n" (Filename.basename path)
                 (List.length r.pages) (List.length legacy) tables
                 (if scanned = [] then "" else Printf.sprintf ", %d scanned page(s) skipped" (List.length scanned))
                 (if warnings = 0 then ""
                  else Printf.sprintf ", %d warning(s): parts of the PDF could not be read, see report.json" warnings);
               List.iter (fun n -> Printf.printf "  wrote %s\n" (Filename.concat outdir n)) written;
               true))
         files stems)
  in
  if ok then 0 else 1

let fonts files force_legacy force_latin =
  List.iter
    (fun path ->
      ignore
        (fail_on path (fun () ->
             let r = Fixer.process ~force_legacy ~force_latin path in
             Printf.printf "%s\n" (Filename.basename path);
             List.iter
               (fun (f : Fixer.font_report) ->
                 Printf.printf "  %-28s %-8s %s\n" f.name f.key (Legacy.describe f.decision);
                 if Legacy.is_kruti f.decision then
                   Printf.printf "      %s\n      -> %s\n" f.sample_raw f.sample_unicode)
               r.fonts;
             true)))
    files;
  0

let convert texts =
  List.iter (fun t -> print_endline (Kruti.convert t)) texts;
  0

let runs path page grep =
  let pages = Extract.pages_of_file path in
  List.iter
    (fun (p : Extract.page) ->
      if p.number = page then
        List.iter
          (fun (r : Extract.run) ->
            let matches =
              grep = ""
              || (let n = String.length grep and t = r.text in
                  let rec go i = i + n <= String.length t && (String.sub t i n = grep || go (i + 1)) in
                  go 0)
            in
            if matches then
              Printf.printf "%7.2f %7.2f %7.2f %5.2f %-10s %S\n" r.x0 r.x1 r.y r.size r.font.key r.text)
          p.runs)
    pages;
  0

let outdir_arg =
  Arg.(value & opt string "gazette-out" & info [ "o"; "output" ] ~docv:"DIR" ~doc:"Directory for the output files.")

let fix_cmd =
  let doc =
    "Write Unicode page text, one CSV per ruled table, and a JSON report for each PDF."
  in
  Cmd.v (Cmd.info "fix" ~doc) Term.(const fix $ files_arg $ outdir_arg $ legacy_arg $ latin_arg)

let fonts_cmd =
  let doc = "List each font in the PDFs and whether its text will be converted, and why." in
  Cmd.v (Cmd.info "fonts" ~doc) Term.(const fonts $ files_arg $ legacy_arg $ latin_arg)

let convert_cmd =
  let doc =
    "Convert Kruti Dev 010 or DevLys 010 text given on the command line to Unicode. The two fonts share one key \
     layout."
  in
  let texts = Arg.(non_empty & pos_all string [] & info [] ~docv:"TEXT") in
  Cmd.v (Cmd.info "convert" ~doc) Term.(const convert $ texts)

let runs_cmd =
  let doc = "Debugging aid: print the raw text runs of one page (x0, x1, baseline, size, font, text)." in
  let file = Arg.(required & pos 0 (some file) None & info [] ~docv:"PDF") in
  let page = Arg.(value & opt int 1 & info [ "page" ] ~docv:"N") in
  let grep = Arg.(value & opt string "" & info [ "grep" ] ~docv:"TEXT" ~doc:"Only runs containing $(docv).") in
  Cmd.v (Cmd.info "runs" ~doc) Term.(const runs $ file $ page $ grep)

let () =
  let doc =
    "Fix government PDFs set in legacy Hindi fonts: Unicode text and tables. Supports Kruti Dev \
     010 and DevLys 010, which share one key layout."
  in
  exit
    (Cmd.eval'
       (Cmd.group (Cmd.info "gazette-pdf-fixer" ~version:"0.1.0" ~doc) [ fix_cmd; fonts_cmd; convert_cmd; runs_cmd ]))
