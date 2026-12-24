(* Walk each page's content stream and collect text runs (with font,
   position and decoded text) and ruling lines (for table detection). *)

type font_info = {
  key : string;  (* unique per font object *)
  name : string;  (* BaseFont, subset prefix removed *)
  extractor : Pdftext.text_extractor;
  two_byte : bool;
  width : int -> float;  (* glyph width in 1/1000 text space units *)
}

type run = {
  font : font_info;
  size : float;  (* effective size in user space *)
  x0 : float;
  x1 : float;
  y : float;  (* baseline *)
  text : string;  (* UTF-8, as the font's encoding decodes it *)
}

type rule = { rx0 : float; ry0 : float; rx1 : float; ry1 : float }

(* Something in the PDF that could not be read. [count] is how many times it
   happened on the page (for a font: how many text operations were lost). *)
type warning = { where : string; subject : string; message : string; mutable count : int }

type page = {
  number : int;
  width : float;
  height : float;
  runs : run list;
  rules : rule list;
  images : int;
  warnings : warning list;  (* in order of first occurrence *)
}

(* Row-vector convention as in the PDF spec: p' = p * m. *)
type m = Pdftransform.transform_matrix

let mul (p : m) (q : m) : m =
  { a = (p.a *. q.a) +. (p.b *. q.c);
    b = (p.a *. q.b) +. (p.b *. q.d);
    c = (p.c *. q.a) +. (p.d *. q.c);
    d = (p.c *. q.b) +. (p.d *. q.d);
    e = (p.e *. q.a) +. (p.f *. q.c) +. q.e;
    f = (p.e *. q.b) +. (p.f *. q.d) +. q.f }

let ident = Pdftransform.i_matrix
let translate x y : m = { ident with e = x; f = y }
let apply (m : m) (x, y) = ((m.a *. x) +. (m.c *. y) +. m.e, (m.b *. x) +. (m.d *. y) +. m.f)

let strip_subset name =
  let name = if String.length name > 0 && name.[0] = '/' then String.sub name 1 (String.length name - 1) else name in
  let n = String.length name in
  if n > 7 && name.[6] = '+'
     && String.for_all (fun c -> c >= 'A' && c <= 'Z') (String.sub name 0 6)
  then String.sub name 7 (n - 7)
  else name

let utf8_of_codepoints cps =
  let b = Buffer.create 16 in
  List.iter (fun c -> if Uchar.is_valid c then Buffer.add_utf_8_uchar b (Uchar.of_int c)) cps;
  Buffer.contents b

let font_info pdf key obj =
  let font = Pdftext.read_font pdf obj in
  let extractor = Pdftext.text_extractor_of_font_real font in
  match font with
  | Pdftext.SimpleFont sf ->
      (* camlpdf fills [fontmetrics] (indexed by code, 0..255) from /Widths
         and usually leaves [widths] empty; take whichever has the code. *)
      let width code =
        match sf.fontmetrics with
        | Some fm when code >= 0 && code < Array.length fm && fm.(code) > 0. -> fm.(code)
        | _ ->
            if code >= sf.firstchar && code <= sf.lastchar && code - sf.firstchar < Array.length sf.widths
            then float_of_int sf.widths.(code - sf.firstchar)
            else 500.
      in
      { key; name = strip_subset sf.basefont; extractor; two_byte = false; width }
  | Pdftext.CIDKeyedFont (name, cid, _) ->
      let tbl = cid.cid_widths in
      let width code =
        match Hashtbl.find_opt tbl code with Some w -> w | None -> cid.cid_default_width
      in
      { key; name = strip_subset name; extractor; two_byte = true; width }
  | Pdftext.StandardFont (sf, _) ->
      { key; name = Pdftext.string_of_standard_font sf; extractor; two_byte = false; width = (fun _ -> 500.) }

type state = {
  mutable ctm : m;
  mutable font : font_info option;
  mutable bad_font : (string * string) option;  (* resource name and error of an unreadable font *)
  mutable size : float;
  mutable tc : float;
  mutable tw : float;
  mutable th : float;
  mutable tl : float;
  mutable rise : float;
}

let copy s = { s with ctm = s.ctm }

let dict_entry pdf key dict =
  match Pdf.lookup_direct pdf key dict with
  | Some (Pdf.Dictionary d) -> d
  | _ -> []

let page_of_pdf pdf number (p : Pdfpage.t) =
  let runs = ref [] and rules = ref [] and images = ref 0 in
  let warnings = ref [] in
  let warn where subject message =
    match List.find_opt (fun w -> w.where = where && w.subject = subject) !warnings with
    | Some w -> w.count <- w.count + 1
    | None -> warnings := { where; subject; message; count = 1 } :: !warnings
  in
  let font_cache : (string, (font_info, string) result) Hashtbl.t = Hashtbl.create 16 in
  let anon = ref 0 in
  let lookup_font resources name =
    match List.assoc_opt name (dict_entry pdf "/Font" resources) with
    | None -> Error "not in the page resources"
    | Some obj -> (
        let key =
          match obj with
          | Pdf.Indirect n -> Printf.sprintf "obj%d" n
          | _ -> incr anon; Printf.sprintf "p%d%s#%d" number name !anon
        in
        match Hashtbl.find_opt font_cache key with
        | Some f -> f
        | None ->
            let f = try Ok (font_info pdf key (Pdf.direct pdf obj)) with e -> Error (Printexc.to_string e) in
            Hashtbl.replace font_cache key f;
            f)
  in
  (* A one byte font decodes each byte on its own, so remember each answer. *)
  let decoded : (string, string option array) Hashtbl.t = Hashtbl.create 8 in
  let decode_bytes (f : font_info) s =
    let known =
      match Hashtbl.find_opt decoded f.key with
      | Some a -> a
      | None -> let a = Array.make 256 None in Hashtbl.replace decoded f.key a; a
    in
    let b = Buffer.create (String.length s) in
    String.iter
      (fun c ->
        let i = Char.code c in
        match known.(i) with
        | Some t -> Buffer.add_string b t
        | None ->
            let t = utf8_of_codepoints (Pdftext.codepoints_of_text f.extractor (String.make 1 c)) in
            known.(i) <- Some t;
            Buffer.add_string b t)
      s;
    Buffer.contents b
  in
  let rec run_ops depth resources (st : state) ops =
    let stack = ref [] in
    let tm = ref ident and tlm = ref ident in
    let path = ref [] and cur = ref (0., 0.) and start = ref (0., 0.) in
    let add_seg (x0, y0) (x1, y1) =
      let x0, y0 = apply st.ctm (x0, y0) and x1, y1 = apply st.ctm (x1, y1) in
      path := { rx0 = x0; ry0 = y0; rx1 = x1; ry1 = y1 } :: !path
    in
    let paint () = rules := !path @ !rules; path := [] in
    let td x y = tlm := mul (translate x y) !tlm; tm := !tlm in
    let show s =
      match st.font with
      | None -> (match st.bad_font with Some (name, msg) -> warn "font" name msg | None -> ())
      | Some f ->
          let n = String.length s in
          let step = if f.two_byte then 2 else 1 in
          let adv = ref 0. in
          let i = ref 0 in
          while !i + step <= n do
            let code =
              if f.two_byte then (Char.code s.[!i] lsl 8) lor Char.code s.[!i + 1] else Char.code s.[!i]
            in
            let w = f.width code /. 1000. *. st.size in
            let space = if (not f.two_byte) && code = 32 then st.tw else 0. in
            adv := !adv +. ((w +. st.tc +. space) *. st.th);
            i := !i + step
          done;
          let trm = mul !tm st.ctm in
          let x0, y = apply trm (0., st.rise) in
          let endm = mul (translate !adv 0.) !tm in
          let x1, _ = apply (mul endm st.ctm) (0., st.rise) in
          let scale = Float.hypot trm.c trm.d in
          let text =
            try
              if f.two_byte then utf8_of_codepoints (Pdftext.codepoints_of_text f.extractor s)
              else decode_bytes f s
            with e -> warn "decode" (f.name ^ " (" ^ f.key ^ ")") (Printexc.to_string e); ""
          in
          if text <> "" then
            runs := { font = f; size = st.size *. scale; x0 = Float.min x0 x1; x1 = Float.max x0 x1; y; text } :: !runs;
          tm := endm
    in
    List.iter
      (fun (op : Pdfops.t) ->
        match op with
        | Op_q -> stack := copy st :: !stack
        | Op_Q -> (
            match !stack with
            | s :: rest ->
                st.ctm <- s.ctm; st.font <- s.font; st.bad_font <- s.bad_font; st.size <- s.size; st.tc <- s.tc;
                st.tw <- s.tw; st.th <- s.th; st.tl <- s.tl; st.rise <- s.rise;
                stack := rest
            | [] -> ())
        | Op_cm m -> st.ctm <- mul m st.ctm
        | Op_BT -> tm := ident; tlm := ident
        | Op_Tf (name, size) ->
            (match lookup_font resources name with
            | Ok f -> st.font <- Some f; st.bad_font <- None
            | Error msg -> st.font <- None; st.bad_font <- Some (name, msg));
            st.size <- size
        | Op_Tc x -> st.tc <- x
        | Op_Tw x -> st.tw <- x
        | Op_Tz x -> st.th <- x /. 100.
        | Op_TL x -> st.tl <- x
        | Op_Ts x -> st.rise <- x
        | Op_Td (x, y) -> td x y
        | Op_TD (x, y) -> st.tl <- -.y; td x y
        | Op_Tm m -> tm := m; tlm := m
        | Op_T' -> td 0. (-.st.tl)
        | Op_Tj s -> show s
        | Op_' s -> td 0. (-.st.tl); show s
        | Op_'' (aw, ac, s) -> st.tw <- aw; st.tc <- ac; td 0. (-.st.tl); show s
        | Op_TJ items ->
            List.iter
              (function
                | Pdf.String s -> show s
                | Pdf.Integer k -> tm := mul (translate (-.float_of_int k /. 1000. *. st.size *. st.th) 0.) !tm
                | Pdf.Real k -> tm := mul (translate (-.k /. 1000. *. st.size *. st.th) 0.) !tm
                | _ -> ())
              items
        | Op_m (x, y) -> cur := (x, y); start := (x, y)
        | Op_l (x, y) -> add_seg !cur (x, y); cur := (x, y)
        | Op_c (_, _, _, _, x, y) | Op_v (_, _, x, y) | Op_y (_, _, x, y) -> cur := (x, y)
        | Op_h -> add_seg !cur !start; cur := !start
        | Op_re (x, y, w, h) ->
            add_seg (x, y) (x +. w, y); add_seg (x +. w, y) (x +. w, y +. h);
            add_seg (x +. w, y +. h) (x, y +. h); add_seg (x, y +. h) (x, y);
            cur := (x, y); start := (x, y)
        | Op_S | Op_s | Op_f | Op_F | Op_f' | Op_B | Op_B' | Op_b | Op_b' -> paint ()
        | Op_n -> path := []
        | InlineImage _ -> incr images
        | Op_Do name when depth < 8 -> (
            match List.assoc_opt name (dict_entry pdf "/XObject" resources) with
            | None -> ()
            | Some xref -> (
                let xobj = Pdf.direct pdf xref in
                match Pdf.lookup_direct pdf "/Subtype" xobj with
                | Some (Pdf.Name "/Image") -> incr images
                | Some (Pdf.Name "/Form") -> (
                    let res = match Pdf.lookup_direct pdf "/Resources" xobj with Some r -> r | None -> resources in
                    let fm =
                      match Pdf.lookup_direct pdf "/Matrix" xobj with
                      | Some (Pdf.Array [ a; b; c; d; e; f ]) ->
                          let g = Pdf.getnum pdf in
                          { Pdftransform.a = g a; b = g b; c = g c; d = g d; e = g e; f = g f }
                      | _ -> ident
                    in
                    let st' = copy st in
                    st'.ctm <- mul fm st.ctm;
                    try run_ops (depth + 1) res st' (Pdfops.parse_operators pdf res [ xref ])
                    with e -> warn "form" name (Printexc.to_string e))
                | _ -> ()))
        | _ -> ())
      ops
  in
  let st = { ctm = ident; font = None; bad_font = None; size = 0.; tc = 0.; tw = 0.; th = 1.; tl = 0.; rise = 0. } in
  (try run_ops 0 p.resources st (Pdfops.parse_operators pdf p.resources p.content)
   with e -> warn "content" "page" (Printexc.to_string e ^ "; text after this point is missing"));
  let x0, y0, x1, y1 =
    try Pdf.parse_rectangle pdf p.mediabox
    with e -> warn "mediabox" "page" (Printexc.to_string e ^ "; using 612 x 792"); (0., 0., 612., 792.)
  in
  { number; width = x1 -. x0; height = y1 -. y0; runs = List.rev !runs; rules = !rules; images = !images;
    warnings = List.rev !warnings }

exception Password_required

(* Many official PDFs are encrypted with an empty user password (they open
   without a prompt but restrict copying). Decrypt those the same way a
   viewer does; refuse anything that needs a real password. *)
let open_pdf path =
  let pdf = Pdfread.pdf_of_file None None path in
  if not (Pdfcrypt.is_encrypted pdf) then pdf
  else match Pdfcrypt.decrypt_pdf "" pdf with
    | Some pdf, _ -> pdf
    | None, _ -> raise Password_required

let pages_of_file path =
  let pdf = open_pdf path in
  List.mapi (fun i p -> page_of_pdf pdf (i + 1) p) (Pdfpage.pages_of_pagetree pdf)
