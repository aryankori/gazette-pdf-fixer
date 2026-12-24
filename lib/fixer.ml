(* Whole-document pipeline: extract, classify fonts, lay out, write. *)

type font_report = {
  key : string;
  name : string;
  decision : Legacy.decision;
  chars : int;
  sample_raw : string;
  sample_unicode : string;
  unmapped : (int * (string * int) list) option;
      (** for a converted font: characters the Kruti table had no mapping for *)
}

type page_result = {
  number : int;
  lines : Layout.line list;
  tables : Layout.table list;
  runs : int;
  images : int;
  warnings : Extract.warning list;
}

type result = { file : string; fonts : font_report list; pages : page_result list }

let truncate_utf8 n s =
  (* cut at a character boundary at or before n bytes *)
  if String.length s <= n then s
  else
    let rec back i = if i > 0 && Char.code s.[i] land 0xC0 = 0x80 then back (i - 1) else i in
    String.sub s 0 (back n)

(* [List.map f l] spread over several cores. [f] must not touch shared mutable
   state. Results keep the order of [l], and if [f] raises, the exception for
   the earliest element is raised, as a plain map would do. *)
let parallel_map f l =
  let items = Array.of_list l in
  let n = Array.length items in
  let out = Array.make n None in
  let next = Atomic.make 0 in
  let rec work () =
    let i = Atomic.fetch_and_add next 1 in
    if i < n then begin
      out.(i) <- Some (try Ok (f items.(i)) with e -> Error (e, Printexc.get_raw_backtrace ()));
      work ()
    end
  in
  let helpers = max 0 (min 8 (min n (Domain.recommended_domain_count ())) - 1) in
  let domains = List.init helpers (fun _ -> Domain.spawn work) in
  work ();
  List.iter Domain.join domains;
  List.init n (fun i ->
      match Option.get out.(i) with
      | Ok v -> v
      | Error (e, bt) -> Printexc.raise_with_backtrace e bt)

let process ?(force_legacy = []) ?(force_latin = []) path =
  let pages = Extract.pages_of_file path in
  let texts : (string, string * Buffer.t) Hashtbl.t = Hashtbl.create 16 in
  let order = ref [] in
  let last : (string, Extract.run) Hashtbl.t = Hashtbl.create 16 in
  List.iter
    (fun (p : Extract.page) ->
      List.iter
        (fun (r : Extract.run) ->
          let _, b =
            match Hashtbl.find_opt texts r.font.key with
            | Some e -> e
            | None ->
                let e = (r.font.name, Buffer.create 256) in
                Hashtbl.replace texts r.font.key e;
                order := r.font.key :: !order;
                e
          in
          (* same spacing rule as the layout: glyphs that touch are one word *)
          (match Hashtbl.find_opt last r.font.key with
          | Some q
            when Float.abs (q.y -. r.y) <= 0.45 *. Float.max r.size 4.
                 && r.x0 -. q.x1 <= 0.2 *. Float.max r.size 1. && r.x0 -. q.x1 > -.r.size -> ()
          | Some _ -> Buffer.add_char b ' '
          | None -> ());
          Hashtbl.replace last r.font.key r;
          Buffer.add_string b r.text)
        p.runs)
    pages;
  let decisions = Hashtbl.create 16 in
  let fonts =
    List.rev_map
      (fun key ->
        let name, b = Hashtbl.find texts key in
        let text = Buffer.contents b in
        let decision = Legacy.classify ~force_legacy ~force_latin ~name text in
        Hashtbl.replace decisions key decision;
        let sample = truncate_utf8 80 (Layout.collapse_spaces text) in
        { key; name; decision; chars = String.length text; sample_raw = sample;
          sample_unicode = 
            (if Legacy.is_kruti decision then
               Kruti.convert ~curly_as_straight:(Legacy.curly_as_straight name) sample
             else sample);
          unmapped = (if Legacy.is_kruti decision then Some (Kruti.passthrough text) else None) })
      !order
  in
  let is_legacy (f : Extract.font_info) =
    match Hashtbl.find_opt decisions f.key with Some d -> Legacy.is_kruti d | None -> false
  in
  (* [is_legacy] only reads [decisions], which is complete by now *)
  let pages =
    parallel_map
      (fun (p : Extract.page) ->
        { number = p.number;
          lines = Layout.lines_of_runs ~is_legacy ~rules:p.rules p.runs;
          tables = Layout.tables ~is_legacy p;
          runs = List.length p.runs;
          images = p.images;
          warnings = p.warnings })
      pages
  in
  { file = path; fonts; pages }

(* ---------- writing ---------- *)

let csv_field s =
  if String.exists (fun c -> c = ',' || c = '"' || c = '\n' || c = '\r') s then
    "\"" ^ String.concat "\"\"" (String.split_on_char '"' s) ^ "\""
  else s

let csv_of_table (t : Layout.table) =
  let b = Buffer.create 1024 in
  Buffer.add_string b "\xEF\xBB\xBF";  (* BOM, so Excel reads the file as UTF-8 *)
  Array.iter
    (fun row ->
      Buffer.add_string b (String.concat "," (Array.to_list (Array.map csv_field row)));
      Buffer.add_string b "\r\n")
    t.cells;
  Buffer.contents b

let text_of_result r =
  let b = Buffer.create 4096 in
  List.iter
    (fun p ->
      Buffer.add_string b (Printf.sprintf "===== page %d =====\n" p.number);
      if p.runs = 0 && p.images > 0 then Buffer.add_string b "[no text layer: scanned page, OCR needed]\n";
      List.iter (fun (l : Layout.line) -> Buffer.add_string b l.ltext; Buffer.add_char b '\n') p.lines;
      Buffer.add_char b '\n')
    r.pages;
  Buffer.contents b

let decision_json (d : Legacy.decision) =
  let kind, why =
    match d with
    | Kruti w -> ("kruti-dev-010", w)
    | Unsupported w -> ("legacy-unsupported", w)
    | Unicode -> ("unicode", "")
    | Latin w -> ("latin", w)
  in
  [ ("encoding", `String kind); ("reason", `String why) ]

(* Number of distinct problems (one per font, form or page part) over all pages. *)
let warning_count r = List.fold_left (fun n p -> n + List.length p.warnings) 0 r.pages

let json_of_result ?stem r ~csv_names =
  let stem = match stem with Some s -> s | None -> Filename.remove_extension (Filename.basename r.file) in
  let tables_json p =
    List.mapi
      (fun i (t : Layout.table) ->
        let x0, y0, x1, y1 = t.bbox in
        `Assoc
          [ ("csv", `String (csv_names p.number i));
            ("rows", `Int (Array.length t.cells));
            ("cols", `Int (if Array.length t.cells = 0 then 0 else Array.length t.cells.(0)));
            ("bbox", `List (List.map (fun v -> `Float (Float.round v)) [ x0; y0; x1; y1 ])) ])
      p.tables
  in
  `Assoc
    [ ("file", `String (Filename.basename r.file));
      ("output_stem", `String stem);
      ("tool", `String "gazette-pdf-fixer");
      ("warning_count", `Int (warning_count r));
      ( "fonts",
        `List
          (List.map
             (fun f ->
               `Assoc
                 ([ ("name", `String f.name); ("id", `String f.key); ("chars", `Int f.chars) ]
                 @ decision_json f.decision
                 @ (match f.unmapped with
                   | None -> []
                   | Some (n, hist) ->
                       [ ("unmapped_chars", `Int n);
                         ("unmapped", `Assoc (List.map (fun (c, k) -> (c, `Int k)) hist)) ])
                 @ [ ("sample_raw", `String f.sample_raw); ("sample_unicode", `String f.sample_unicode) ]))
             r.fonts) );
      ( "pages",
        `List
          (List.map
             (fun p ->
               `Assoc
                 [ ("page", `Int p.number);
                   ("text_runs", `Int p.runs);
                   ("images", `Int p.images);
                   ("scanned", `Bool (p.runs = 0 && p.images > 0));
                   ( "warnings",
                     `List
                       (List.map
                          (fun (w : Extract.warning) ->
                            `Assoc
                              [ ("where", `String w.where); ("subject", `String w.subject);
                                ("message", `String w.message); ("count", `Int w.count) ])
                          p.warnings) );
                   ("tables", `List (tables_json p)) ])
             r.pages) ) ]

let write_file path contents =
  let oc = open_out_bin path in
  output_string oc contents;
  close_out oc

(* Create [dir] and any missing parents. *)
let rec mkdir_p dir =
  if Sys.file_exists dir then begin
    if not (Sys.is_directory dir) then failwith (dir ^ " exists and is not a folder")
  end
  else begin
    let parent = Filename.dirname dir in
    if parent <> dir then mkdir_p parent;
    try Sys.mkdir dir 0o755 with Sys_error _ when Sys.file_exists dir && Sys.is_directory dir -> ()
  end

let base_stem path = Filename.remove_extension (Filename.basename path)

(* Output names for a batch of PDFs written to one folder, in input order.
   A file keeps its own name unless another file in the batch has the same
   name (ignoring case, as Windows does); those get their parent folder's
   name in front ("jan/report.pdf" is jan_report). A name that is still
   taken gets _2, _3, ... in input order. *)
let output_stems paths =
  let lc = String.lowercase_ascii in
  let stems = List.map base_stem paths in
  let clashes s = List.length (List.filter (fun t -> lc t = lc s) stems) > 1 in
  let prefixed =
    List.map2
      (fun path s ->
        let parent = Filename.basename (Filename.dirname path) in
        if clashes s && parent <> "." && parent <> "" && parent <> Filename.dir_sep then parent ^ "_" ^ s else s)
      paths stems
  in
  let used = Hashtbl.create 16 in
  List.map
    (fun s ->
      let rec pick n =
        let c = if n = 1 then s else Printf.sprintf "%s_%d" s n in
        if Hashtbl.mem used (lc c) then pick (n + 1) else (Hashtbl.replace used (lc c) (); c)
      in
      pick 1)
    prefixed

let write ?stem r ~outdir =
  mkdir_p outdir;
  let stem = match stem with Some s -> s | None -> base_stem r.file in
  let csv_name page i = Printf.sprintf "%s_p%d_t%d.csv" stem page (i + 1) in
  let written = ref [] in
  let out name contents =
    write_file (Filename.concat outdir name) contents;
    written := name :: !written
  in
  out (stem ^ ".txt") (text_of_result r);
  List.iter (fun p -> List.iteri (fun i t -> out (csv_name p.number i) (csv_of_table t)) p.tables) r.pages;
  out (stem ^ ".report.json") (Yojson.Safe.pretty_to_string (json_of_result ~stem r ~csv_names:csv_name) ^ "\n");
  List.rev !written
