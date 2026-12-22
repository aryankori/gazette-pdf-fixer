(* Converter tests. Vectors are public sample text or common words. *)

let convert = Gazette.Kruti.convert

let%expect_test "regression vectors shared with kruti_dev_converter" =
  List.iter
    (fun s -> print_endline (convert s))
    [ "v"; "vk"; "vkS"; "W"; "kW"; "fd"; "dZ"; "dke"; "Hkkjr";
      "Hkkjr ,d fo'kky ns'k gS tks nf{k.k ,f'k;k esa fLFkr gSA" ];
  [%expect {|
    अ
    आ
    औ
    ॅ
    ॉ
    कि
    र्क
    काम
    भारत
    भारत एक विशाल देश है जो दक्षिण एशिया में स्थित है।
    |}]

let%expect_test "half form plus aa stroke, and half form plus vowel sign" =
  List.iter
    (fun s -> print_endline (convert s))
    [ "Lkkou"; "Ekkuo"; "Ikkuh"; "cYYkk"; "Rkkjk"; "Iqfyl"; "QhLk"; "izk:Ik"; "{ks=ksa"; "Lks"; "Dks" ];
  [%expect {|
    सावन
    मानव
    पानी
    बल्ला
    तारा
    पुलिस
    फीस
    प्रारूप
    क्षेत्रों
    से
    के
    |}]

let%expect_test "glyphs seen in real government PDFs" =
  List.iter
    (fun s -> print_endline (convert s))
    [ "vko”;d"; "“kklu"; "izns'k"; "'kfDr;ksa"; "vo'ks\"k"; "inkséfr"; "iznÙk";
      "ykWV"; "bysDVªWkfud"; "Mªk¶V"; "_.k"; "Øe'k%"; "fefJr"; "yV~Vk";
      "izkbZt"; "rsS;kj"; "lk>snkj"; "laKs;"; "c<+us"; "#i;s"; "vkS|ksfxd"; "m)s';";
      "v)ZU;kf;d"; "QkWeZ"; "dk;kZy;"; "vf/kfu;e"; "e/;izns'k"; "iathd`r";
      "?ku ehVj"; "yM+dk" ];
  [%expect {|
    आवश्यक
    शासन
    प्रदेश
    शक्तियों
    अवशेष
    पदोन्नति
    प्रदत्त
    लॉट
    इलेक्ट्रॉनिक
    ड्राफ्ट
    ऋण
    क्रमशः
    मिश्रित
    लट्टा
    प्राईज
    तैयार
    साझेदार
    संज्ञेय
    बढ़ने
    रुपये
    औद्योगिक
    उद्धेश्य
    अर्द्धन्यायिक
    फॉर्म
    कार्यालय
    अधिनियम
    मध्यप्रदेश
    पंजीकृत
    घन मीटर
    लड़का
    |}]

let%expect_test "punctuation, colon and digits" =
  List.iter
    (fun s -> print_endline (convert s))
    [ "lwpuk dk vf/kdkj vf/kfu;e & 2005"; "fyd % 12"; "gSa%&"; "e-iz-";
      "1]50]000@&"; "¼1½"; "la0 45" ];
  [%expect {|
    सूचना का अधिकार अधिनियम - 2005
    लिक : 12
    हैं:-
    म.प्र.
    1,50,000/-
    (1)
    सं0 45
    |}]


let%expect_test "tra glyph followed by one or two aa strokes" =
  List.iter (fun s -> print_endline (convert s)) [ "i=ksa"; "Ik=kksa"; "Ik="; "{ks=kksa"; "ek=k" ];
  [%expect {|
    पत्रों
    पत्रों
    पत्र
    क्षेत्रों
    मात्रा
    |}]

let%expect_test "a sign typed twice is kept once" =
  List.iter (fun s -> print_endline (convert s)) [ "yss[kk"; "xks'kkkyk"; "vaaxzsth"; "iqfykl"; "inkFkkZsa"; "ifj;ksstuk" ];
  [%expect {|
    लेखा
    गोशाला
    अंग्रेजी
    पुलिास
    पदार्थों
    परियोजना
    |}]

let%expect_test "characters with no Kruti Dev mapping are counted" =
  let n, hist = Gazette.Kruti.passthrough "Hkkjr 2024 \u{B2} \u{20AC}\u{20AC} ok\t!" in
  Printf.printf "%d:%s\n" n (String.concat "" (List.map (fun (c, k) -> Printf.sprintf " %s=%d" c k) hist));
  [%expect {| 3: ²=1 €=2 |}]

let%expect_test "curly quotes: double ones are sha, single ones are ssa" =
  (* Word swaps the straight quote keys for curly ones, which the font draws
     differently. The last vector is a typist's slip the page really prints. *)
  List.iter
    (fun s -> print_endline (convert s))
    [ "fo\u{201D}ks\u{2019}k"; "izdks\u{2019}B"; "\u{2018}k"; "\u{201C}kklu"; "izns\u{2019}k" ];
  [%expect {|
    विशेष
    प्रकोष्ठ
    ष
    शासन
    प्रदेष
    |}]

let%expect_test "keys checked against the glyphs of the font itself" =
  List.iter
    (fun s -> print_endline (convert s))
    [ "2 $ 2"; "D;k\\"; "lquks!"; "\u{DF}Hkkjr\u{DE}"; "\u{152}\u{192}"; "L=h \u{F3}h"; "d\u{A8} d\u{AE} d\u{A9} d\u{A2}";
      "o\u{B1} oZa"; "\u{B8}k"; "\u{B4}"; "lks\u{B7}ge~"; "8 \u{BB} 2" ];
  [%expect {|
    2 + 2
    क्या?
    सुनो!
    “भारत”
    ०१
    स्त्री स्त्री
    को को कौ के
    र्वं र्वं
    य
    ञ
    सोऽहम्
    8 ÷ 2
    |}]
