(* Font classification tests. *)

let classify = Gazette.Legacy.classify
let describe = Gazette.Legacy.describe

let%expect_test "classification" =
  let show name text = print_endline (describe (classify ~name text)) in
  show "KrutiDev010" "";
  show "CIDFont+F1" "fo|ky; ds Nk=ksa dks iqLrdsa nh tkrh gSa vkSj mudh ijh{kk gksrh gS";
  show "CIDFont+F2" "Annual list of office records kept in the district";
  show "CIDFont+F3" "B-138 394";
  show "Mangal" "मध्यप्रदेश";
  show "Krishna" "anything";
  [%expect {|
    kruti-dev-010 (font name)
    kruti-dev-010 (content: k is 18% of 50 letters)
    latin (content: k is 2.4% of 42 letters)
    latin (too little text to tell (1 letters))
    unicode
    legacy, not converted (legacy font without a mapping in this version)
    |}]

let%expect_test "font names match on whole tokens" =
  let english = "Annual list of office records kept in the district" in
  let show name = Printf.printf "%-16s %s\n" name (describe (classify ~name english)) in
  List.iter show
    [ "AkrutiDev"; "AkrutiDevPriya"; "Akruti Dev"; "AKRUTIDEV";
      "Amanda"; "DiagramSans"; "Agrandir"; "Krishnamurthy";
      "KrutiDev010"; "KRUTIDEV010"; "Kruti Dev 010"; "DevLys010"; "Walkman-Chanakya905" ];
  [%expect {|
    AkrutiDev        legacy, not converted (legacy font without a mapping in this version)
    AkrutiDevPriya   legacy, not converted (legacy font without a mapping in this version)
    Akruti Dev       legacy, not converted (legacy font without a mapping in this version)
    AKRUTIDEV        legacy, not converted (legacy font without a mapping in this version)
    Amanda           latin (content: k is 2.4% of 42 letters)
    DiagramSans      latin (content: k is 2.4% of 42 letters)
    Agrandir         latin (content: k is 2.4% of 42 letters)
    Krishnamurthy    latin (content: k is 2.4% of 42 letters)
    KrutiDev010      kruti-dev-010 (font name)
    KRUTIDEV010      kruti-dev-010 (font name)
    Kruti Dev 010    kruti-dev-010 (font name)
    DevLys010        kruti-dev-010 (font name; DevLys 010 has the Kruti Dev 010 key layout)
    Walkman-Chanakya905 legacy, not converted (legacy font without a mapping in this version)
    |}]

let%expect_test "DevLys is converted with the Kruti table and says so" =
  List.iter
    (fun name -> print_endline (describe (classify ~name "")))
    [ "DevLys 010"; "DEVLYS010"; "Kruti Dev 010" ];
  [%expect {|
    kruti-dev-010 (font name; DevLys 010 has the Kruti Dev 010 key layout)
    kruti-dev-010 (font name; DevLys 010 has the Kruti Dev 010 key layout)
    kruti-dev-010 (font name)
    |}]