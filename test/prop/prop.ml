(* Property tests: rules that must hold for any input, checked on random text.
   QCheck shrinks a failing input to a short one before it prints it. *)
open Gazette
open QCheck

let uchars s =
  let rec go i acc =
    if i >= String.length s then List.rev acc
    else
      let d = String.get_utf_8_uchar s i in
      go (i + Uchar.utf_decode_length d) (Uchar.to_int (Uchar.utf_decode_uchar d) :: acc)
  in
  go 0 []

(* Text as a typist of these fonts makes it: keys from the mapping table. The
   reph key Z and the short i key f come up more often than the rest, as they
   are the ones that move. *)
let keys = Array.of_list (List.map (fun (src, _, _) -> src) Kruti.tokens)

let typed =
  let key = Gen.(oneof_weighted [ (6, oneof_array keys); (2, oneof_list [ "Z"; "f" ]); (1, oneof_list [ " "; "7"; "%" ]) ]) in
  make ~print:(Printf.sprintf "%S") ~shrink:Shrink.string Gen.(map (String.concat "") (list_size (int_bound 30) key))

let any_bytes = make ~print:(Printf.sprintf "%S") ~shrink:Shrink.string Gen.(string_size ~gen:char (int_bound 60))

let valid_utf8 =
  Test.make ~count:5000 ~name:"output is valid UTF-8, whatever bytes come in" any_bytes (fun s ->
      String.is_valid_utf_8 (Kruti.convert s))

let marker_never_leaks =
  Test.make ~count:5000 ~name:"the private reph marker never reaches the output" typed (fun s ->
      not (List.mem 0xE000 (uchars (Kruti.convert s))))

let latin_letters_never_leak =
  Test.make ~count:5000 ~name:"no Latin letter of typed text is left over" typed (fun s ->
      String.for_all (fun c -> not ((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z'))) (Kruti.convert s))

let words_are_independent =
  Test.make ~count:5000 ~name:"a space separates: words convert the same alone or together" (pair typed typed)
    (fun (a, b) ->
      (* after a space '%' is a colon, and before one the rules look at the
         letter in front, so start the second word with a plain letter *)
      let b = "d" ^ b in
      Kruti.convert (a ^ " " ^ b) = Kruti.convert a ^ " " ^ Kruti.convert b)

let reph_goes_first =
  let cons = Gen.oneof_list [ "d"; "x"; "t"; "e"; "j"; "y"; "l"; "g" ] in
  let sign = Gen.oneof_list [ ""; "k"; "h"; "q"; "s"; "ks" ] in
  Test.make ~count:2000 ~name:"a reph typed after a syllable is written before it"
    (make ~print:(fun (c, v) -> c ^ v) Gen.(pair cons sign))
    (fun (c, v) -> Kruti.convert (c ^ v ^ "Z") = "र्" ^ Kruti.convert (c ^ v))

let long_lines_are_quick =
  Test.make ~count:4 ~name:"200,000 rephs on one line take under 5 seconds"
    (oneof_list [ "Z"; "dZ"; "dsZ"; "DZ" ])
    (fun unit ->
      let t = Sys.time () in
      ignore (Kruti.convert (String.concat "" (List.init 200_000 (fun _ -> unit))));
      Sys.time () -. t < 5.)

let () =
  exit
    (QCheck_base_runner.run_tests ~verbose:true
       [ valid_utf8; marker_never_leaks; latin_letters_never_leak; words_are_independent; reph_goes_first;
         long_lines_are_quick ])
