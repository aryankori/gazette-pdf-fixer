(* Kruti Dev 010 / DevLys 010 to Unicode. See kruti.mli.

   Pipeline over one string:
   1. token substitution, longest token first, with the reph written as a
      private-use marker;
   2. half form followed by the aa stroke becomes the full consonant
      (typists write स as "Lk": half sa plus the stem), and a half form
      followed by any other vowel sign loses its virama ("Iq" is पु);
   3. the short i matra moves after the consonant cluster it was typed
      before;
   4. the reph marker becomes र् in front of the syllable it was typed
      after. *)

let reph_marker = Uchar.of_int 0xE000

(* (legacy, unicode, seen in corpus). "\u{E000}" is the reph marker. *)
let tokens =
  [ (* independent vowels *)
    ("vkW", "ऑ", false); ("vks", "ओ", true); ("vkS", "औ", true);
    ("vk", "आ", true); ("v", "अ", true); ("bZ", "ई", true); ("b", "इ", true);
    ("m", "उ", true); ("Å", "ऊ", true); (",s", "ऐ", true); (",", "ए", true);
    ("_", "ऋ", true);
    (* full consonants *)
    ("d", "क", true); ("[k", "ख", true); ("x", "ग", true); ("?k", "घ", true);
    ("Ä", "घ", false); ("³", "ङ", false); ("p", "च", true); ("N", "छ", true);
    ("t", "ज", true); (">", "झ", true); ("¥", "ञ", true); ("V", "ट", true);
    ("B", "ठ", true); ("M", "ड", true); ("<", "ढ", true); (".k", "ण", true);
    ("r", "त", true); ("Fk", "थ", true); ("n", "द", true); ("/k", "ध", true);
    ("èk", "ध", false); ("u", "न", true); ("i", "प", true); ("Q", "फ", true);
    ("c", "ब", true); ("Hk", "भ", true); ("e", "म", true); (";", "य", true);
    ("j", "र", true); ("y", "ल", true); ("G", "ळ", false); ("o", "व", true);
    ("'k", "श", true); ("\"k", "ष", true); ("l", "स", true); ("g", "ह", true);
    (* Word turns the straight quote keys into curly quotes, and the font puts
       the other letter on them: both curly double quotes are sha, both curly
       single quotes are ssa. Checked against the glyphs of the font itself
       and of fonts embedded in real PDFs. This holds for Kruti Dev 010;
       see [straighten_quotes] for 040. *)
    ("’k", "ष", true); ("‘k", "ष", true); ("”k", "श", true); ("“k", "श", true);
    (* half forms *)
    ("D", "क्", true); ("[", "ख्", true); ("X", "ग्", true); ("?", "घ्", true);
    ("P", "च्", true); ("T", "ज्", true); ("÷", "झ्", false); (".", "ण्", true);
    ("R", "त्", true); ("F", "थ्", true); ("/", "ध्", true); ("è", "ध्", false);
    ("Ë", "ध्", false); ("U", "न्", true); ("I", "प्", true); ("¶", "फ्", true);
    ("C", "ब्", true); ("H", "भ्", true); ("E", "म्", true); ("Y", "ल्", true);
    ("O", "व्", true); ("'", "श्", true); ("’", "ष्", true); ("‘", "ष्", true);
    ("”", "श्", true); ("“", "श्", true); ("\"", "ष्", true); ("L", "स्", true);
    ("º", "ह्", false);
    (* conjunct glyphs *)
    ("{", "क्ष्", true); ("K", "ज्ञ", true); ("J", "श्र", true); ("=", "त्र", true);
    ("Ø", "क्र", true); ("ô", "क्क", false); ("ä", "क्त", false);
    ("}", "द्व", true); ("|", "द्य", true); (")", "द्ध", true); ("é", "न्न", true);
    ("Ù", "त्त्", true); ("Ì", "द्द", false); ("í", "द्द", false);
    ("ê", "ट्ट", false); ("ë", "ट्ठ", false); ("ì", "ड्ड", false);
    ("ï", "ड्ढ", false); ("æ", "द्र", false); ("ç", "प्र", false);
    ("Á", "प्र", false); ("Ý", "फ्र", false); ("à", "ह्न", false);
    ("á", "ह्य", false); ("â", "हृ", false); ("ã", "ह्म", false);
    ("\u{2013}", "दृ", false); ("\u{2014}", "कृ", false); ("#", "रु", true); (":", "रू", true);
    (* vowel signs and marks *)
    ("k", "ा", true); ("h", "ी", true); ("q", "ु", true); ("w", "ू", true);
    ("f", "ि", true); ("`", "ृ", true); ("s", "े", true); ("S", "ै", true); ("ks", "ो", true);
    ("kS", "ौ", true); ("kW", "ॉ", true); ("Wk", "ॉ", true); ("W", "ॅ", true);
    ("a", "ं", true); ("¡", "ँ", true); ("~", "्", true); ("+", "़", true);
    ("z", "्र", true); ("ª", "्र", true); ("Z", "\u{E000}", true);
    (* punctuation and digits *)
    ("AA", "॥", true); ("A", "।", true); ("-", ".", true); ("&", "-", true);
    ("@", "/", true); ("]", ",", true); ("¼", "(", true); ("½", ")", true);
    ("¿", "{", false); ("À", "}", false); ("¾", "=", false); ("^", "‘", true);
    ("*", "’", true); ("Þ", "”", false); ("ß", "“", false); ("(", ";", false);
    ("ñ", "॰", false); ("Œ", "०", false); ("å", "०", false); ("ƒ", "१", false);
    ("„", "२", false); ("…", "३", false); ("†", "४", false); ("‡", "५", false);
    ("ˆ", "६", false); ("‰", "७", false); ("Š", "८", false); ("‹", "९", false);
    ("$", "+", false); ("\\", "?", false); ("!", "!", false); ("»", "÷", false);
    ("ø", "{", false);
    (* less common glyphs, read off the font itself *)
    ("´", "ञ", false); ("·", "ऽ", false); ("¸", "य्", false); ("«", "त्र्", false);
    ("ó", "स्त्र", false); ("£", "ख्र", false); ("¨", "ो", false); ("®", "ो", false);
    ("©", "ौ", false); ("¢", "े", false); ("±", "\u{E000}ं", false); ("õ", "\u{E000}ैं", false) ]

(* Tokens bucketed by first byte, each bucket longest first. *)
let table =
  let t = Array.make 256 [] in
  List.iter
    (fun (src, dst, _) ->
      let b = Char.code src.[0] in
      t.(b) <- (src, dst) :: t.(b))
    tokens;
  Array.map
    (List.sort (fun (a, _) (b, _) -> compare (String.length b) (String.length a)))
    t

let starts_with s i prefix =
  let n = String.length prefix in
  i + n <= String.length s && String.sub s i n = prefix

(* Step 1. '%' is the visarga glyph, but typists also use it as a colon:
   after a space or a digit, or before '&' (the ":-" of "निम्नलिखित हैं:-"),
   it is written out as ':'. *)
let substitute ?(on_pass = fun _ -> ()) s =
  let buf = Buffer.create (String.length s * 2) in
  let n = String.length s in
  let rec go i =
    if i >= n then ()
    else if s.[i] = '%' then begin
      let prev = if i = 0 then ' ' else s.[i - 1] in
      let next = if i + 1 < n then s.[i + 1] else ' ' in
      let colon = prev = ' ' || (prev >= '0' && prev <= '9') || next = '&' in
      Buffer.add_string buf (if colon then ":" else "ः");
      go (i + 1)
    end
    else if starts_with s i "=kk" then begin
      (* A typist's slip seen in several PDFs: the page prints two aa strokes
         after the tra glyph, which is no Hindi word. Keep one, here, before
         the second k can join a following s or S. *)
      Buffer.add_string buf "त्र";
      go (i + 2)
    end
    else
      match List.find_opt (fun (src, _) -> starts_with s i src) table.(Char.code s.[i]) with
      | Some (src, dst) ->
          let j = i + String.length src in
          (* A half form followed by the k stroke is the full consonant: the
             stroke is its stem. Bind it here, before "ks" or "kS" could take
             the k as part of the o or au matra. *)
          let ends_in_virama = String.length dst >= 3 && String.ends_with ~suffix:"\u{094D}" dst in
          if ends_in_virama && src <> "~" && j < n && s.[j] = 'k' then begin
            Buffer.add_string buf (String.sub dst 0 (String.length dst - 3));
            go (j + 1)
          end
          else begin
            Buffer.add_string buf dst;
            go j
          end
      | None ->
          let d = String.get_utf_8_uchar s i in
          let len = Uchar.utf_decode_length d in
          let c = String.sub s i len in
          (match c with
          | " " | "\t" | "\n" | "\r" -> ()
          | _ when len = 1 && c.[0] >= '0' && c.[0] <= '9' -> ()
          | _ -> on_pass c);
          Buffer.add_string buf c;
          go (i + len)
  in
  go 0;
  Buffer.contents buf

let decode s =
  let rec go i acc =
    if i >= String.length s then List.rev acc
    else
      let d = String.get_utf_8_uchar s i in
      go (i + Uchar.utf_decode_length d) (Uchar.utf_decode_uchar d :: acc)
  in
  Array.of_list (go 0 [])

let encode a =
  let b = Buffer.create (Array.length a * 3) in
  Array.iter (Buffer.add_utf_8_uchar b) a;
  Buffer.contents b

let code u = Uchar.to_int u
let is_consonant u =
  let c = code u in
  (c >= 0x0915 && c <= 0x0939) || (c >= 0x0958 && c <= 0x095F) || (c >= 0x0978 && c <= 0x097F)
let is_nukta u = code u = 0x093C
let is_virama u = code u = 0x094D
let is_vowel_sign u = let c = code u in c >= 0x093E && c <= 0x094C
let is_sign u = is_vowel_sign u || (let c = code u in c >= 0x0901 && c <= 0x0903)
let aa = 0x093E
let short_i = 0x093F

(* Step 2. *)
let fix_half_forms a =
  let out = ref [] in
  let n = Array.length a in
  let i = ref 0 in
  while !i < n do
    let u = a.(!i) in
    (* e then ai (or ai then e) print as a single ai: the strokes overlap *)
    (* A sign typed twice is never valid. Most overprint and look single; a
       second aa stroke does show on the page. Keep one either way. *)
    if is_sign u && !i + 1 < n && Uchar.equal u a.(!i + 1) then incr i
    else if code u = 0x0947 && !i + 1 < n && code a.(!i + 1) = 0x0948 then incr i
    else if code u = 0x0948 && !i + 1 < n && code a.(!i + 1) = 0x0947 then begin
      out := u :: !out;
      i := !i + 2
    end
    else if is_virama u && !i + 1 < n && code a.(!i + 1) = aa then i := !i + 2
    else if is_virama u && !i + 1 < n && is_vowel_sign a.(!i + 1) && code a.(!i + 1) <> short_i
    then incr i
    else begin
      out := u :: !out;
      incr i
    end
  done;
  Array.of_list (List.rev !out)

(* End (exclusive) of the consonant cluster starting at [k], or [k] if none. *)
let cluster_end a k =
  let n = Array.length a in
  if k >= n || not (is_consonant a.(k)) then k
  else begin
    let j = ref (k + 1) in
    if !j < n && is_nukta a.(!j) then incr j;
    while !j + 1 < n && is_virama a.(!j) && is_consonant a.(!j + 1) do
      j := !j + 2;
      if !j < n && is_nukta a.(!j) then incr j
    done;
    !j
  end

(* Step 3. *)
let move_short_i a =
  let a = Array.copy a in
  let n = Array.length a in
  let i = ref 0 in
  while !i < n do
    if code a.(!i) = short_i then begin
      let e = cluster_end a (!i + 1) in
      if e > !i + 1 then begin
        Array.blit a (!i + 1) a !i (e - !i - 1);
        a.(e - 1) <- Uchar.of_int short_i;
        i := e
      end
      else incr i
    end
    else incr i
  done;
  a

let ra = Uchar.of_int 0x0930
let virama = Uchar.of_int 0x094D

(* Step 4. A reph goes in front of the consonant cluster of the syllable it
   follows. One pass, so that a long line of rephs takes linear time: [st]
   tracks the open syllable while reading, and [rephs] counts how many go
   before each output position. *)
type syllable =
  | Closed  (** nothing here can take a reph *)
  | Consonant of int  (** cluster from this position, ending in a consonant *)
  | Nukta of int  (** the same, ending in a nukta *)
  | Virama of int  (** the same, ending in a virama: open for a consonant *)
  | Signs of int  (** the same, followed by vowel signs or marks *)

let place_reph a =
  let n = Array.length a in
  (* at most two output characters for each input character *)
  let out = Array.make (2 * n) ra and rephs = Array.make (2 * n) 0 in
  let len = ref 0 and st = ref Closed in
  let push u =
    let here = !len in
    out.(here) <- u;
    incr len;
    st :=
      if is_consonant u then (match !st with Virama s -> Consonant s | _ -> Consonant here)
      else if is_nukta u then (match !st with Consonant s -> Nukta s | _ -> Closed)
      else if is_virama u then (match !st with Consonant s | Nukta s -> Virama s | _ -> Closed)
      else if is_sign u then (match !st with Consonant s | Nukta s | Signs s -> Signs s | _ -> Closed)
      else Closed
  in
  Array.iter
    (fun u ->
      if not (Uchar.equal u reph_marker) then push u
      else
        match !st with
        | Consonant s | Nukta s | Signs s -> rephs.(s) <- rephs.(s) + 1
        | Closed | Virama _ ->
            push ra;
            push virama)
    a;
  let res = ref [] in
  for i = !len - 1 downto 0 do
    res := out.(i) :: !res;
    for _ = 1 to rephs.(i) do
      res := ra :: virama :: !res
    done
  done;
  Array.of_list !res

(* Step 5. An aa stroke split from its e or ai stroke by a reph is one sign:
   aa + e is o, aa + ai is au, and o + e is still o. *)
let merge_signs a =
  let rec go = function
    | x :: y :: rest when code x = aa && code y = 0x0947 -> go (Uchar.of_int 0x094B :: rest)
    | x :: y :: rest when code x = aa && code y = 0x0948 -> go (Uchar.of_int 0x094C :: rest)
    | x :: y :: rest when code x = 0x094B && code y = 0x0947 -> go (x :: rest)
    | x :: rest -> x :: go rest
    | [] -> []
  in
  Array.of_list (go (Array.to_list a))

let passthrough s =
  let counts = Hashtbl.create 8 and order = ref [] and total = ref 0 in
  ignore
    (substitute s ~on_pass:(fun c ->
         incr total;
         match Hashtbl.find_opt counts c with
         | Some k -> Hashtbl.replace counts c (k + 1)
         | None -> Hashtbl.replace counts c 1; order := c :: !order));
  (!total, List.rev_map (fun c -> (c, Hashtbl.find counts c)) !order)

(* Kruti Dev 040 draws the same glyph on a curly quote as on the straight one *)
let straighten_quotes s =
  let b = Buffer.create (String.length s) in
  let rec go i =
    if i < String.length s then begin
      let d = String.get_utf_8_uchar s i in
      let n = Uchar.utf_decode_length d in
      (match Uchar.to_int (Uchar.utf_decode_uchar d) with
      | 0x2018 | 0x2019 -> Buffer.add_char b '\''
      | 0x201C | 0x201D -> Buffer.add_char b '"'
      | _ -> Buffer.add_string b (String.sub s i n));
      go (i + n)
    end
  in
  go 0;
  Buffer.contents b

let convert ?(curly_as_straight = false) s =
  (if curly_as_straight then straighten_quotes s else s)
  |> substitute |> decode |> fix_half_forms |> move_short_i |> place_reph |> merge_signs |> encode
