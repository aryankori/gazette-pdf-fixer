(* Decide, per font, whether its text is in a legacy Hindi encoding.

   PDFs often hide the real font name (Word's "Microsoft Print to PDF"
   writes CIDFont+F1, CIDFont+F2, ...), so the name alone is not enough.
   For an unnamed font the decision uses all of that font's text in the
   document: in Kruti Dev text the key k (the aa matra) is about one letter
   in seven, while in English it is under one in a hundred. *)

type decision =
  | Kruti of string  (** convert; the string says why *)
  | Unsupported of string  (** a legacy font without a mapping here *)
  | Unicode  (** already Unicode Devanagari *)
  | Latin of string  (** ordinary text, left alone *)

(* Font names are matched on whole tokens, never on substrings, so Akruti is
   not Kruti and Amanda is not Aman. A name splits at anything that is not a
   letter or digit, where a lower case letter meets an upper case one, and
   where letters meet digits: "AkrutiDev" is akruti + dev, "DevLys010" is
   dev + lys + 010. Up to three neighbouring tokens are also joined, so
   "DevLys" matches devlys and "4CGandhi" matches 4cgandhi. *)
let name_tokens name =
  let toks = ref [] and cur = Buffer.create 16 in
  let flush () =
    if Buffer.length cur > 0 then toks := String.lowercase_ascii (Buffer.contents cur) :: !toks;
    Buffer.clear cur
  in
  let kind c =
    if c >= 'a' && c <= 'z' then `Lower
    else if c >= 'A' && c <= 'Z' then `Upper
    else if c >= '0' && c <= '9' then `Digit
    else `Other
  in
  let prev = ref `Other in
  String.iter
    (fun c ->
      let k = kind c in
      (match (!prev, k) with
      | _, `Other -> flush ()
      | `Lower, `Upper | `Digit, (`Lower | `Upper) | (`Lower | `Upper), `Digit -> flush ()
      | _ -> ());
      if k <> `Other then Buffer.add_char cur c;
      prev := k)
    name;
  flush ();
  let toks = Array.of_list (List.rev !toks) in
  let n = Array.length toks in
  List.concat
    (List.init n (fun i ->
         List.filter_map
           (fun len -> if i + len <= n then Some (String.concat "" (Array.to_list (Array.sub toks i len))) else None)
           [ 1; 2; 3 ]))

let kruti_names = [ "kruti"; "krutidev"; "devlys" ]

(* DevLys 010 shares the Kruti Dev 010 key layout. Checked by comparing glyph
   shapes: DevLys fonts embedded in 23 PDFs against Kruti Dev 010. All 92
   characters those PDFs use have the same shape on the same key. Rarer keys
   (most accented ones) did not occur and are assumed to match. *)
let devlys_note = "font name; DevLys 010 has the Kruti Dev 010 key layout"

(* Kruti Dev 040 differs from 010 on the curly quotes: they draw the same
   letter as the straight quotes. Checked on an embedded Kruti Dev 040 Wide,
   where both curly single quotes and the closing double quote have the glyph
   shape of the straight one; the opening double quote did not occur and is
   assumed to match. Other numbered variants have not been checked and are
   read like 010. *)
let curly_as_straight name = List.mem "040" (name_tokens name)

let unsupported_names =
  [ "akruti"; "akrutidev"; "chanakya"; "krishna"; "walkman"; "agra"; "shusha"; "4cgandhi"; "aman" ]

let has_devanagari s =
  let rec go i =
    i < String.length s
    && (let d = String.get_utf_8_uchar s i in
        let c = Uchar.to_int (Uchar.utf_decode_uchar d) in
        (c >= 0x0900 && c <= 0x097F) || go (i + Uchar.utf_decode_length d))
  in
  go 0

type stats = { letters : int; k : int }

let stats s =
  let letters = ref 0 and k = ref 0 in
  String.iter
    (fun c ->
      if (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') then incr letters;
      if c = 'k' then incr k)
    s;
  { letters = !letters; k = !k }

let min_letters = 20
let k_threshold = 0.06

let classify ?(force_legacy = []) ?(force_latin = []) ~name text =
  let toks = name_tokens name in
  let named l = List.exists (fun t -> List.mem t l) toks in
  if List.mem name force_latin then Latin "forced by --not-legacy"
  else if List.mem name force_legacy then Kruti "forced by --legacy"
  else if named unsupported_names then Unsupported "legacy font without a mapping in this version"
  else if named [ "devlys" ] then Kruti devlys_note
  else if named kruti_names then Kruti "font name"
  else if has_devanagari text then Unicode
  else
    let { letters; k } = stats text in
    let ratio = if letters = 0 then 0. else float_of_int k /. float_of_int letters in
    if letters >= min_letters && ratio >= k_threshold then
      Kruti (Printf.sprintf "content: k is %.0f%% of %d letters" (ratio *. 100.) letters)
    else if letters < min_letters then Latin (Printf.sprintf "too little text to tell (%d letters)" letters)
    else Latin (Printf.sprintf "content: k is %.1f%% of %d letters" (ratio *. 100.) letters)

let is_kruti = function Kruti _ -> true | _ -> false

let describe = function
  | Kruti why -> "kruti-dev-010 (" ^ why ^ ")"
  | Unsupported why -> "legacy, not converted (" ^ why ^ ")"
  | Unicode -> "unicode"
  | Latin why -> "latin (" ^ why ^ ")"
