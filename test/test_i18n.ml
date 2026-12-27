(** I18n tests *)

open Kirin

let basic_tests = [
  "create", `Quick, (fun () ->
    let i18n = I18n.create () in
    Alcotest.(check string) "default locale" "en" (I18n.detect_locale i18n "")
  );

  "create with default locale", `Quick, (fun () ->
    let i18n = I18n.create ~default_locale:"ko" () in
    Alcotest.(check string) "default locale" "ko" (I18n.detect_locale i18n "")
  );

  "add translations", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_translations "en" [
           ("greeting", "Hello");
           ("farewell", "Goodbye");
         ] in
    Alcotest.(check bool) "has locale" true (I18n.has_locale "en" i18n)
  );

  "the last text of a key counts", `Quick, (fun () ->
    let i18n = I18n.create () |> I18n.add_translations "en" [("hi", "Hello"); ("hi", "Hi")] in
    Alcotest.(check string) "text" "Hi" (I18n.translate i18n ~locale:"en" "hi")
  );

  "available locales", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_translations "en" [("greeting", "Hello")]
      |> I18n.add_translations "ko" [("greeting", "안녕하세요")] in
    Alcotest.(check (list string)) "locales" ["en"; "ko"] (I18n.available_locales i18n)
  );

  "adding returns a new catalogue", `Quick, (fun () ->
    let before = I18n.create () |> I18n.add_translations "en" [("greeting", "Hello")] in
    let after =
      before
      |> I18n.add_translations "en" [("greeting", "Hi")]
      |> I18n.add_translations "ko" [("greeting", "안녕")]
      |> I18n.set_fallback ~locale:"en" ~fallback:"ko"
    in
    let greeting i18n locale = I18n.translate i18n ~locale "greeting" in
    Alcotest.(check string) "after: replaced" "Hi" (greeting after "en");
    Alcotest.(check string) "after: added" "안녕" (greeting after "ko");
    Alcotest.(check string) "before: the same text" "Hello" (greeting before "en");
    Alcotest.(check (list string)) "before: the same locales" ["en"] (I18n.available_locales before)
  );

  "case of a locale does not matter", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_translations "pt-BR" [("yes", "sim")]
      |> I18n.add_translations "pt-br" [("no", "não")] in
    Alcotest.(check int) "one locale" 1 (List.length (I18n.available_locales i18n));
    Alcotest.(check string) "first text" "sim" (I18n.translate i18n ~locale:"PT-BR" "yes");
    Alcotest.(check string) "second text" "não" (I18n.translate i18n ~locale:"pt-BR" "no")
  );

  "refuses a locale that no request can ask for", `Quick, (fun () ->
    let i18n = I18n.create () in
    let refused caller locale build =
      Alcotest.check_raises (caller ^ " " ^ locale)
        (Invalid_argument
           (Printf.sprintf {|I18n.%s: "%s" is not a language tag like "ko" or "ko-KR"|} caller locale))
        (fun () -> ignore (build locale))
    in
    List.iter
      (fun locale ->
        refused "create" locale (fun default_locale -> I18n.create ~default_locale ());
        refused "add_translations" locale (fun locale -> I18n.add_translations locale [] i18n);
        refused "add_plural" locale (fun locale -> I18n.add_plural locale ~key:"k" ~one:"" ~other:"" i18n);
        refused "set_fallback" locale (fun locale -> I18n.set_fallback ~locale ~fallback:"en" i18n);
        refused "set_fallback" locale (fun fallback -> I18n.set_fallback ~locale:"en" ~fallback i18n))
      [""; "ko_KR"; "ko-"; "ko KR"; "kor/../en"; "1a"; "abcdefghi"; "en-abcdefghi"; "*"; "한국어";
       "english"; "common"; "abcd"; "k"; "x-en"]
  );
]

let translation_tests = [
  "simple translation", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_translations "en" [("greeting", "Hello")] in
    let msg = I18n.translate i18n ~locale:"en" "greeting" in
    Alcotest.(check string) "translation" "Hello" msg
  );

  "translation with interpolation", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_translations "en" [("greeting", "Hello, {{name}}!")] in
    let msg = I18n.translate i18n ~locale:"en" ~args:[("name", "World")] "greeting" in
    Alcotest.(check string) "translation" "Hello, World!" msg
  );

  "multiple interpolations", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_translations "en" [
           ("message", "{{user}} sent {{count}} messages");
         ] in
    let msg = I18n.translate i18n ~locale:"en"
      ~args:[("user", "Alice"); ("count", "5")] "message" in
    Alcotest.(check string) "translation" "Alice sent 5 messages" msg
  );

  "missing key returns key", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_translations "en" [("greeting", "Hello")] in
    let msg = I18n.translate i18n ~locale:"en" "unknown.key" in
    Alcotest.(check string) "returns key" "unknown.key" msg
  );

  "fallback to default locale", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_translations "en" [("greeting", "Hello")]
      |> I18n.add_translations "ko" [] in
    let msg = I18n.translate i18n ~locale:"ko" "greeting" in
    Alcotest.(check string) "fallback" "Hello" msg
  );

  "korean translation", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_translations "ko" [
           ("greeting", "안녕하세요, {{name}}님!");
         ] in
    let msg = I18n.translate i18n ~locale:"ko" ~args:[("name", "홍길동")] "greeting" in
    Alcotest.(check string) "korean" "안녕하세요, 홍길동님!" msg
  );
]

(* One text, in English. *)
let translated ?args ?count text =
  let i18n = I18n.create () |> I18n.add_translations "en" [("text", text)] in
  I18n.translate i18n ~locale:"en" ?args ?count "text"

let argument_tests = [
  "a backslash is plain text", `Quick, (fun () ->
    List.iter
      (fun name ->
        Alcotest.(check string) name ("Hello " ^ name ^ "!") (translated "Hello {{name}}!" ~args:[("name", name)]))
      [{|C:\|}; {|\1|}; {|\0|}; {|a\\b|}; {|\|}; "$1 & $&"]
  );

  "a value is not read for placeholders", `Quick, (fun () ->
    Alcotest.(check string) "a value that names another" "{{b}} {{a}}"
      (translated "{{a}} {{b}}" ~args:[("a", "{{b}}"); ("b", "{{a}}")]);
    Alcotest.(check string) "a value that names itself" "{{a}}" (translated "{{a}}" ~args:[("a", "{{a}}")]);
    Alcotest.(check string) "a value that names the count" "{{count}}: 3"
      (translated "{{name}}: {{count}}" ~args:[("name", "{{count}}")] ~count:3)
  );

  "refuses a text with an unclosed placeholder", `Quick, (fun () ->
    let i18n = I18n.create () in
    let refused caller key text build =
      Alcotest.check_raises (caller ^ " " ^ text)
        (Invalid_argument (Printf.sprintf {|I18n.%s: "%s" has a "{{" that is not closed|} caller key))
        (fun () -> ignore (build text))
    in
    List.iter
      (fun text ->
        refused "add_translations" "hi" text (fun text ->
          I18n.add_translations "en" [("title", "Shop"); ("hi", text)] i18n);
        refused "add_plural" "items.other" text (fun other ->
          I18n.add_plural "en" ~key:"items" ~one:"an item" ~other i18n))
      ["Hello {{name"; "Hello {{name}"; "{{"; "{{a {{b}}"; "{{b}} {{a"; "{{a}b}}"; "{{a{b}}"; "{{{{a}}}}"];
    let add ?zero ?one ?two ?few ?many () =
      I18n.add_plural "ar" ~key:"items" ?zero ?one ?two ?few ?many ~other:"" i18n
    in
    refused "add_plural" "items.zero" "{{" (fun zero -> add ~zero ());
    refused "add_plural" "items.one" "{{" (fun one -> add ~one ());
    refused "add_plural" "items.two" "{{" (fun two -> add ~two ());
    refused "add_plural" "items.few" "{{" (fun few -> add ~few ());
    refused "add_plural" "items.many" "{{" (fun many -> add ~many ())
  );

  "refuses an invisible space in a placeholder", `Quick, (fun () ->
    Alcotest.check_raises "between the braces"
      (Invalid_argument {|I18n.add_translations: "text" has the invisible character U+00A0 in a placeholder|})
      (fun () -> ignore (translated "Bonjour {{\u{a0}name}}"));
    Alcotest.(check string) "elsewhere" "3\u{a0}: oui\u{202f}!"
      (translated "{{count}}\u{a0}: {{answer}}\u{202f}!" ~args:[("answer", "oui")] ~count:3)
  );

  "other braces are plain text", `Quick, (fun () ->
    List.iter
      (fun (text, expected) ->
        Alcotest.(check string) text expected (translated text ~args:[("a", "1")]))
      [ ("{", "{"); ("}", "}"); ("}}", "}}"); ("{a}", "{a}"); ("{ {a}}", "{ {a}}"); ("{{a}}}}", "1}}");
        ("{{{a}}}", "{1}"); ("{{}}", "{{}}") ]
  );

  "a name without a value stays", `Quick, (fun () ->
    Alcotest.(check string) "stays" "Hello {{name}}" (translated "Hello {{name}}" ~args:[("nme", "Ann")])
  );

  "count in a text without plural forms", `Quick, (fun () ->
    Alcotest.(check string) "inserted" "3 of 5" (translated "{{count}} of {{all}}" ~args:[("all", "5")] ~count:3)
  );

  "a count that the caller has formatted", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_plural "en" ~key:"items" ~one:"{{count}} item" ~other:"{{count}} items" in
    Alcotest.(check string) "shown" "1,234 items"
      (I18n.translate i18n ~locale:"en" ~count:1234 ~args:[("count", "1,234")] "items")
  );
]

let plural_tests = [
  "without a count", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_plural "en" ~key:"items" ~one:"{{count}} item" ~other:"{{count}} items" in
    Alcotest.(check string) "no invented number" "{{count}} items" (I18n.translate i18n ~locale:"en" "items")
  );

  "the language of the text picks the form", `Quick, (fun () ->
    (* 0 is singular in French and plural in English. *)
    let i18n = I18n.create ~default_locale:"fr" ()
      |> I18n.add_translations "en" [("title", "Cart")]
      |> I18n.add_plural "fr" ~key:"items" ~one:"{{count}} article" ~other:"{{count}} articles" in
    Alcotest.(check string) "French text for an English page" "0 article"
      (I18n.translate i18n ~locale:"en" ~count:0 "items")
  );

  "english plural one", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_plural "en" ~key:"items" ~one:"{{count}} item" ~other:"{{count}} items" in
    let msg = I18n.translate i18n ~locale:"en" ~count:1 "items" in
    Alcotest.(check string) "one" "1 item" msg
  );

  "english plural other", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_plural "en" ~key:"items" ~one:"{{count}} item" ~other:"{{count}} items" in
    let msg = I18n.translate i18n ~locale:"en" ~count:5 "items" in
    Alcotest.(check string) "other" "5 items" msg
  );

  "english plural zero as other", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_plural "en" ~key:"items" ~one:"{{count}} item" ~other:"{{count}} items" in
    let msg = I18n.translate i18n ~locale:"en" ~count:0 "items" in
    Alcotest.(check string) "zero as other" "0 items" msg
  );

  "french plural zero/one same", `Quick, (fun () ->
    (* French treats 0 and 1 as singular *)
    let i18n = I18n.create ()
      |> I18n.add_plural "fr" ~key:"items"
           ~one:"{{count}} élément"
           ~other:"{{count}} éléments" in
    let msg0 = I18n.translate i18n ~locale:"fr" ~count:0 "items" in
    let msg1 = I18n.translate i18n ~locale:"fr" ~count:1 "items" in
    Alcotest.(check string) "zero" "0 élément" msg0;
    Alcotest.(check string) "one" "1 élément" msg1
  );

  "korean no plural", `Quick, (fun () ->
    (* Korean has no plural distinction *)
    let i18n = I18n.create ()
      |> I18n.add_plural "ko" ~key:"items"
           ~one:"{{count}}개"  (* Won't be used *)
           ~other:"{{count}}개" in
    let msg1 = I18n.translate i18n ~locale:"ko" ~count:1 "items" in
    let msg5 = I18n.translate i18n ~locale:"ko" ~count:5 "items" in
    Alcotest.(check string) "one" "1개" msg1;
    Alcotest.(check string) "five" "5개" msg5
  );

  "russian plural few", `Quick, (fun () ->
    (* Russian has complex plural rules *)
    let i18n = I18n.create ()
      |> I18n.add_plural "ru" ~key:"items"
           ~one:"{{count}} элемент"
           ~few:"{{count}} элемента"
           ~many:"{{count}} элементов"
           ~other:"{{count}} элементов" in
    let msg1 = I18n.translate i18n ~locale:"ru" ~count:1 "items" in
    let msg2 = I18n.translate i18n ~locale:"ru" ~count:2 "items" in
    let msg5 = I18n.translate i18n ~locale:"ru" ~count:5 "items" in
    Alcotest.(check string) "one" "1 элемент" msg1;
    Alcotest.(check string) "few" "2 элемента" msg2;
    Alcotest.(check string) "many" "5 элементов" msg5
  );

  "polish plural (west slavic)", `Quick, (fun () ->
    (* Polish: exactly 1 -> One, 2-4/22-24/32-34 -> Few, rest -> Many, for
       which ~other stands in here. Unlike Russian, where 21 -> One. *)
    let i18n = I18n.create ()
      |> I18n.add_plural "pl" ~key:"items"
           ~one:"{{count}} plik"
           ~few:"{{count}} pliki"
           ~other:"{{count}} plików" in
    let msg1 = I18n.translate i18n ~locale:"pl" ~count:1 "items" in
    let msg2 = I18n.translate i18n ~locale:"pl" ~count:2 "items" in
    let msg5 = I18n.translate i18n ~locale:"pl" ~count:5 "items" in
    let msg21 = I18n.translate i18n ~locale:"pl" ~count:21 "items" in
    let msg22 = I18n.translate i18n ~locale:"pl" ~count:22 "items" in
    Alcotest.(check string) "one" "1 plik" msg1;
    Alcotest.(check string) "few" "2 pliki" msg2;
    Alcotest.(check string) "other" "5 plików" msg5;
    Alcotest.(check string) "21 other" "21 plików" msg21;
    Alcotest.(check string) "22 few" "22 pliki" msg22
  );

  "russian 21 is one", `Quick, (fun () ->
    (* Russian: 21 -> One (unlike Polish). Verify the split works both ways. *)
    let i18n = I18n.create ()
      |> I18n.add_plural "ru" ~key:"items"
           ~one:"{{count}} элемент"
           ~few:"{{count}} элемента"
           ~many:"{{count}} элементов"
           ~other:"{{count}} элементов" in
    let msg21 = I18n.translate i18n ~locale:"ru" ~count:21 "items" in
    let msg22 = I18n.translate i18n ~locale:"ru" ~count:22 "items" in
    let msg11 = I18n.translate i18n ~locale:"ru" ~count:11 "items" in
    Alcotest.(check string) "21 one" "21 элемент" msg21;
    Alcotest.(check string) "22 few" "22 элемента" msg22;
    Alcotest.(check string) "11 many" "11 элементов" msg11
  );

  "arabic plural two", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_plural "ar" ~key:"items" ~one:"عنصر" ~two:"عنصران" ~few:"عناصر" ~other:"عنصر" in
    Alcotest.(check string) "two" "عنصران" (I18n.translate i18n ~locale:"ar" ~count:2 "items");
    Alcotest.(check string) "few" "عناصر" (I18n.translate i18n ~locale:"ar" ~count:3 "items")
  );

  "a form that is left out", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_plural "ko" ~key:"items" ~other:"{{count}}개"
      |> I18n.add_plural "ru" ~key:"items" ~one:"{{count}} файл" ~other:"{{count}} файла" in
    Alcotest.(check string) "only other" "1개" (I18n.translate i18n ~locale:"ko" ~count:1 "items");
    Alcotest.(check string) "many is missing" "5 файла" (I18n.translate i18n ~locale:"ru" ~count:5 "items")
  );

  "a form that the language does not use", `Quick, (fun () ->
    let texts locale =
      let i18n =
        I18n.create ()
        |> I18n.add_plural locale ~key:"n" ~zero:"z" ~one:"o" ~two:"t" ~few:"f" ~many:"m" ~other:"x"
      in
      List.map (fun count -> I18n.translate i18n ~locale ~count "n") [0; 1; 2; 3; 5]
    in
    Alcotest.(check (list string)) "Korean has one form" ["x"; "x"; "x"; "x"; "x"] (texts "ko");
    Alcotest.(check (list string)) "English has two" ["x"; "o"; "x"; "x"; "x"] (texts "en");
    Alcotest.(check (list string)) "Russian has no zero" ["m"; "o"; "f"; "f"; "m"] (texts "ru")
  );

  "refuses a language without a rule", `Quick, (fun () ->
    Alcotest.check_raises "Klingon"
      (Invalid_argument "I18n.add_plural: no plural rule for the language of \"tlh\"")
      (fun () -> ignore (I18n.add_plural "tlh" ~key:"items" ~one:"wa'" ~other:"law'" (I18n.create ())))
  );

  "arabic plural zero", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_plural "ar" ~key:"items"
           ~zero:"لا عناصر"
           ~one:"عنصر واحد"
           ~other:"عناصر" in
    let msg = I18n.translate i18n ~locale:"ar" ~count:0 "items" in
    Alcotest.(check string) "zero" "لا عناصر" msg
  );
]

let accept_language_tests = [
  "parse simple", `Quick, (fun () ->
    let locales = I18n.parse_accept_language "en" in
    Alcotest.(check (list string)) "locales" ["en"] locales
  );

  "parse with region", `Quick, (fun () ->
    let locales = I18n.parse_accept_language "en-US" in
    Alcotest.(check (list string)) "locales" ["en-US"] locales
  );

  "parse multiple", `Quick, (fun () ->
    let locales = I18n.parse_accept_language "en-US,en;q=0.9,ko;q=0.8" in
    Alcotest.(check (list string)) "locales" ["en-US"; "en"; "ko"] locales
  );

  "parse with quality sort", `Quick, (fun () ->
    let locales = I18n.parse_accept_language "ko;q=0.5,en;q=0.9,ja;q=0.7" in
    Alcotest.(check (list string)) "sorted by quality" ["en"; "ja"; "ko"] locales
  );

  "detect locale", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_translations "en" [("greeting", "Hello")]
      |> I18n.add_translations "ko" [("greeting", "안녕하세요")] in
    let locale = I18n.detect_locale i18n "ko-KR,ko;q=0.9,en;q=0.8" in
    Alcotest.(check string) "detected" "ko" locale
  );

  "detect locale fallback", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_translations "en" [("greeting", "Hello")] in
    let locale = I18n.detect_locale i18n "ja,zh" in
    Alcotest.(check string) "fallback to default" "en" locale
  );

  "parse leaves out what accepts nothing", `Quick, (fun () ->
    List.iter
      (fun (header, expected) ->
        Alcotest.(check (list string)) header expected (I18n.parse_accept_language header))
      [ ("", []); (" , ,", []); ("*", []); ("en, *;q=0.5", ["en"]); ("en, ko;q=0", ["en"]);
        ("en;q=0.001, ko;q=0.000", ["en"]);
        ("en ; q=0.5 , ko\t;Q=0.8", ["ko"; "en"]);
        ("fr;q=0.5, ko;q=0.5, en;q=0.5", ["fr"; "ko"; "en"]);
        ("ko;q=2, en;q=0.1", ["en"]); ("ko;q=0.1234, en;q=0.1", ["en"]);
        ("ko;q=, en;q=0.1", ["en"]); ("ko;q=-1, en;q=0.1", ["en"]); ("ko;q=nan, en", ["en"]);
        ("ko;level=1, en", ["en"]); ("ko;q=1;q=1, en", ["en"]);
        ("ko_KR, <b>, en-, -en, en", ["en"]); ("verylonglanguage, en", ["en"]);
        (* An old tag that is well-formed, though no locale can have this name. *)
        ("i-klingon, en;q=0.5", ["i-klingon"; "en"]) ]
  );
]

let locale_for ?default_locale locales header =
  let add t locale = I18n.add_translations locale [("locale", locale)] t in
  I18n.detect_locale (List.fold_left add (I18n.create ?default_locale ()) locales) header

(* Each case: the locales, the header, the answer. *)
let check_locales ?default_locale cases =
  List.iter
    (fun (locales, header, expected) ->
      Alcotest.(check string)
        (Printf.sprintf "%s for %S" (String.concat " " locales) header)
        expected (locale_for ?default_locale locales header))
    cases

let negotiation_tests = [
  "weights", `Quick, (fun () ->
    check_locales
      [ (["en"; "ko"], "en;q=0.5, ko;q=0.9", "ko");
        (["en"; "ko"], "fr, ko;q=0.1", "ko");
        (["en"; "ko"], "ko;q=0.5, en;q=0.5", "ko");
        (["en"; "ko"], "ko;q=0.09, en;q=0.1", "en") ]
  );

  "a region finds the language", `Quick, (fun () ->
    (* The example of RFC 4647, section 3.4. *)
    let range = "zh-Hant-CN-x-private1-private2" in
    check_locales
      [ (["en"; "ko"], "ko-KR", "ko");
        (["en"; "ko"; "ko-KR"], "ko-KR", "ko-KR");
        (["en"; "zh"; "zh-Hant"; "zh-Hant-CN"], range, "zh-Hant-CN");
        (["en"; "zh"; "zh-Hant"], range, "zh-Hant");
        (["en"; "zh"], range, "zh");
        (["en"; "zh-Hans"], range, "en");
        (["en"; "de-CH-1996"], "de-CH, en;q=0.5", "de-CH-1996");
        (["en"; "ko"], "ko-KR, en;q=0.9", "ko") ]
  );

  "whole parts are compared", `Quick, (fun () ->
    check_locales
      [ (["en"; "ko"], "kok", "en");
        (["en"; "kok"], "ko", "en");
        (["en"; "zh-CN"], "zh-TW", "en");
        (["en"; "pt-BR"], "pt-PT", "en");
        (["en"; "de"], "d", "en");
        (["en"; "sr-Latn"], "sr-Lat", "en") ]
  );

  "a language finds its variants", `Quick, (fun () ->
    check_locales
      [ (["en"; "pt-BR"], "pt", "pt-BR");
        (["en"; "pt-BR"], "pt-PT, pt;q=0.9", "pt-BR");
        (["en"; "zh-Hant-TW"], "zh-Hant", "zh-Hant-TW");
        (* The header names one of them later. *)
        (["en"; "zh-HK"; "zh-TW"], "zh-CN,zh;q=0.8,zh-TW;q=0.7,zh-HK;q=0.5,en;q=0.3", "zh-TW");
        (* The first in the alphabet. *)
        (["ko"; "en-US"; "en-GB"], "en", "en-GB") ];
    check_locales ~default_locale:"en-US" [ (["ko"; "en-GB"; "en-US"], "en", "en-US") ]
  );

  "a region tells the script", `Quick, (fun () ->
    let chrome_in_taiwan = "zh-TW,zh;q=0.9,en-US;q=0.8,en;q=0.7" in
    let both = ["en"; "zh-Hans"; "zh-Hant"] in
    check_locales
      [ (both, chrome_in_taiwan, "zh-Hant"); (both, "zh-HK,zh;q=0.9", "zh-Hant"); (both, "zh-MO", "zh-Hant");
        (both, "zh-CN,zh;q=0.9", "zh-Hans"); (both, "zh-SG", "zh-Hans");
        (["en"; "zh-CN"; "zh-Hant-TW"], chrome_in_taiwan, "zh-Hant-TW");
        (["en"; "zh-CN"; "zh-TW"], chrome_in_taiwan, "zh-TW");
        (["en"; "sr-Cyrl"; "sr-Latn"], "sr-ME,sr;q=0.9", "sr-Latn");
        (["en"; "bs-Cyrl"; "bs-Latn"], "bs-BA", "bs-Latn");
        (* An old form of yue-HK, and a tag without a region: "lb" is about line breaks. *)
        (both, "zh-yue-HK", "zh-Hant"); (["en"; "ku-Arab"; "ku-Latn"], "ku-u-lb-strict", "ku-Latn") ]
  );

  "the order within a language", `Quick, (fun () ->
    (* The last of these names is the answer, then the one before it, and so on. *)
    let rec check_from_the_last header = function
      | [] -> ()
      | names ->
        let last = List.nth names (List.length names - 1) in
        check_locales [ ("en" :: names, header, last) ];
        check_from_the_last header (List.filter (( <> ) last) names)
    in
    check_from_the_last "zh-TW" ["zh"; "zh-HK"; "zh-Hant"; "zh-Hant-TW"; "zh-TW"];
    check_from_the_last "zh-Hant-TW" ["zh"; "zh-HK"; "zh-Hant"; "zh-TW"; "zh-Hant-TW"];
    check_from_the_last "zh" ["zh-Hant"; "zh-SG"; "zh-Hans"; "zh"];
    check_locales
      [ (["en"; "zh-TW"], "zh-CN", "en"); (["en"; "zh-CN"], "zh-Hant", "en");
        (["en"; "zh"; "zh-TW"], "zh-Hant-HK", "zh-TW"); (["en"; "zh-CN"; "zh-HK"], "zh-Hans-HK", "zh-CN") ]
  );

  "a language alone has its usual script", `Quick, (fun () ->
    check_locales
      [ (["en"; "bs-Cyrl"; "bs-Latn"], "bs", "bs-Latn"); (["en"; "yue-Hans"; "yue-Hant"], "yue", "yue-Hant");
        (["en"; "zh-HK"; "zh-SG"], "zh", "zh-SG");
        (* The header says more about it. *)
        (["en"; "zh-CN"; "zh-TW"], "zh, zh-HK;q=0.9", "zh-TW");
        (["en"; "zh-CN"; "zh-TW"], "zh, zh-HK;q=0.9, zh-CN;q=0.8", "zh-TW");
        (["en"; "bs-Cyrl"; "bs-Latn"], "bs, bs-Cyrl;q=0.5", "bs-Cyrl");
        (["en"; "zh-CN"; "zh-HK"], "zh, zh-TW;q=0", "zh-CN") ];
    check_locales ~default_locale:"zh-TW" [ (["zh-CN"; "zh-TW"], "zh", "zh-CN") ]
  );

  "never the other script", `Quick, (fun () ->
    let simplified = ["zh"; "zh-CN"; "zh-Hans"; "zh-Hans-SG"] in
    let traditional = ["zh-HK"; "zh-Hant"; "zh-Hant-TW"; "zh-TW"] in
    let rec catalogues = function
      | [] -> [ [] ]
      | name :: names ->
        let without = catalogues names in
        List.map (List.cons name) without @ without
    in
    List.iter
      (fun (right, languages) ->
        List.iter
          (fun names ->
            if List.exists (fun name -> List.mem name right) names then
              List.iter
                (fun header ->
                  let answer = locale_for ("en" :: names) header in
                  if not (List.mem answer right) then
                    Alcotest.failf "%s for %S in %s" answer header (String.concat " " names))
                (List.concat_map (fun language -> [ language; language ^ ",zh;q=0.9,en;q=0.8" ]) languages))
          (catalogues (simplified @ traditional)))
      [ (simplified, ["zh"; "zh-CN"; "zh-SG"; "zh-Hans"; "zh-Hans-HK"]);
        (traditional, ["zh-TW"; "zh-HK"; "zh-US"; "zh-Hant"; "zh-Hant-HK"]) ]
  );

  "a weight of 0 refuses", `Quick, (fun () ->
    check_locales
      [ (["en"; "ko"], "fr, ko;q=0", "en");
        (["en"; "ko"], "ko-KR, ko;q=0", "en");
        (["ko"; "en-US"; "en-GB"], "en, en-GB;q=0", "en-US");
        (["ko"; "en-US"; "en-GB"], "en-GB, en;q=0", "en-GB");
        (["ko"; "en-US"], "en-GB, en;q=0", "en") ];
    (* There is nothing else to answer with. *)
    check_locales [ (["en"; "ko"], "en;q=0", "en"); (["en"; "ko"], "*;q=0", "en") ]
  );

  "any language", `Quick, (fun () ->
    check_locales
      [ (["en"; "ko"], "*", "en"); (["en"; "ko"], "*, ko;q=0.5", "ko"); (["en"; "ko"], "fr, *;q=0.5", "en") ]
  );

  "case", `Quick, (fun () ->
    check_locales [ (["en"; "ko-KR"], "KO-kr", "ko-KR"); (["en"; "ZH-hant"], "zh-HANT-tw", "ZH-hant") ]
  );

  "malformed header", `Quick, (fun () ->
    check_locales
      [ (["en"; "ko"], "", "en"); (["en"; "ko"], ";;,;q=1", "en"); (["en"; "ko"], "ko;q=x", "en");
        (["en"; "ko"], "ko;q=x, ko-KR;q=0.1", "ko") ]
  );
]

let translator_tests = [
  "translator for header", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_translations "en" [("greeting", "Hello, {{name}}!")]
      |> I18n.add_translations "ko" [("greeting", "안녕하세요, {{name}}님!")] in
    let t = I18n.translator_for_header i18n (Some "ko") in
    let msg = t "greeting" ~args:[("name", "홍길동")] () in
    Alcotest.(check string) "korean translator" "안녕하세요, 홍길동님!" msg
  );

  "translator for none header", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_translations "en" [("greeting", "Hello")] in
    let t = I18n.translator_for_header i18n None in
    let msg = t "greeting" () in
    Alcotest.(check string) "default locale" "Hello" msg
  );

  "translator", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_translations "en" [("greeting", "Hello"); ("bye", "Bye")]
      |> I18n.add_translations "ko" [("greeting", "안녕하세요")] in
    let t = I18n.translator i18n ~locale:"ko" in
    Alcotest.(check string) "its language" "안녕하세요" (t "greeting" ());
    Alcotest.(check string) "missing text" "Bye" (t "bye" ());
    Alcotest.(check string) "unknown locale" "Hello" (I18n.translator i18n ~locale:"xx" "greeting" ());
    Alcotest.(check string) "a locale that is no language tag" "Hello"
      (I18n.translator i18n ~locale:"../ko" "greeting" ())
  );

  "domains do not share a text", `Quick, (fun () ->
    let i18n = I18n.create () |> I18n.add_translations "en" [("hi", "{{name}}, {{name}} and {{name}}!")] in
    (* Nothing can hold a translation half way, so this needs many of them. *)
    let repetitions = 20_000 in
    let translate_as name () =
      let expected = Printf.sprintf "%s, %s and %s!" name name name in
      let is_right _ = I18n.translate i18n ~locale:"en" ~args:[("name", name)] "hi" = expected in
      Seq.for_all is_right (Seq.init repetitions Fun.id)
    in
    let domains = List.map (fun name -> Domain.spawn (translate_as name)) ["a"; "bb"; "ccc"] in
    Alcotest.(check (list bool)) "each has its own texts" [true; true; true] (List.map Domain.join domains)
  );

  "requests do not share a language", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_translations "en" [("greeting", "Hello")]
      |> I18n.add_translations "ko" [("greeting", "안녕하세요")] in
    (* Every request waits, after its language is known, until all have come
       that far. *)
    let languages = List.init 20 (fun i -> if i mod 2 = 0 then "en" else "ko") in
    let all_here, open_gate = Eio.Promise.create () in
    let arrived = ref 0 in
    let request language =
      let t = I18n.translator_for_header i18n (Some language) in
      incr arrived;
      if !arrived = List.length languages then Eio.Promise.resolve open_gate ();
      Eio.Promise.await all_here;
      t "greeting" ()
    in
    let answers = Eio_mock.Backend.run (fun () -> Eio.Fiber.List.map request languages) in
    Alcotest.(check (list string)) "each its own"
      (List.map (function "ko" -> "안녕하세요" | _ -> "Hello") languages) answers
  );
]

let locale_management_tests = [
  "set fallback", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_translations "en" [("greeting", "Hello")]
      |> I18n.add_translations "en-US" []
      |> I18n.set_fallback ~locale:"en-US" ~fallback:"en" in
    let msg = I18n.translate i18n ~locale:"en-US" "greeting" in
    Alcotest.(check string) "fallback used" "Hello" msg
  );

  "set fallback rejects self-loop", `Quick, (fun () ->
    let i18n = I18n.create () |> I18n.add_translations "en" [] in
    Alcotest.check_raises "self loop"
      (Invalid_argument "I18n.set_fallback: locale \"en\" cannot fall back to itself")
      (fun () -> ignore (I18n.set_fallback ~locale:"en" ~fallback:"en" i18n))
  );

  "set fallback rejects a self-loop in another case", `Quick, (fun () ->
    Alcotest.check_raises "self loop"
      (Invalid_argument "I18n.set_fallback: locale \"en\" cannot fall back to itself")
      (fun () -> ignore (I18n.set_fallback ~locale:"en" ~fallback:"EN" (I18n.create ())))
  );

  "fallback comes before the default locale", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_translations "en" [("greeting", "Hello"); ("bye", "Bye")]
      |> I18n.add_translations "pt" [("greeting", "Olá")]
      |> I18n.set_fallback ~locale:"pt-BR" ~fallback:"pt" in
    Alcotest.(check (list string)) "pt-BR is a locale now" ["en"; "pt"; "pt-BR"] (I18n.available_locales i18n);
    Alcotest.(check string) "fallback" "Olá" (I18n.translate i18n ~locale:"pt-BR" "greeting");
    Alcotest.(check string) "default" "Bye" (I18n.translate i18n ~locale:"pt-BR" "bye")
  );

  "set fallback rejects multi-step cycle", `Quick, (fun () ->
    let i18n = I18n.create ()
      |> I18n.add_translations "en" []
      |> I18n.add_translations "ko" []
      |> I18n.set_fallback ~locale:"ko" ~fallback:"en" in
    Alcotest.check_raises "ko -> en already; en -> ko would cycle"
      (Invalid_argument
         "I18n.set_fallback: \"en\" -> \"ko\" would create a fallback cycle")
      (fun () -> ignore (I18n.set_fallback ~locale:"en" ~fallback:"ko" i18n))
  );

  "set fallback rejects a 20-locale cycle", `Quick, (fun () ->
    let size = 20 in
    let locale i = Printf.sprintf "en-c%02d" i in
    let i18n =
      List.fold_left
        (fun t i -> I18n.set_fallback ~locale:(locale i) ~fallback:(locale (i + 1)) t)
        (I18n.create ())
        (List.init (size - 1) Fun.id)
    in
    let last = locale (size - 1) and first = locale 0 in
    Alcotest.check_raises "closing link rejected"
      (Invalid_argument
         (Printf.sprintf "I18n.set_fallback: %S -> %S would create a fallback cycle"
            last first))
      (fun () -> ignore (I18n.set_fallback ~locale:last ~fallback:first i18n))
  );

  "18-step fallback chain translates", `Quick, (fun () ->
    let steps = 18 in
    let locale i = Printf.sprintf "en-l%02d" i in
    let i18n =
      List.fold_left
        (fun t i -> I18n.set_fallback ~locale:(locale i) ~fallback:(locale (i + 1)) t)
        (I18n.create () |> I18n.add_translations (locale steps) [("greeting", "end")])
        (List.init steps Fun.id)
    in
    Alcotest.(check string) "last locale reached" "end"
      (I18n.translate i18n ~locale:(locale 0) "greeting")
  );
]

let formatting_tests = [
  "format number en", `Quick, (fun () ->
    let formatted = I18n.format_number ~locale:"en" 1234567.89 in
    Alcotest.(check string) "english format" "1,234,567.89" formatted
  );

  "format number de", `Quick, (fun () ->
    let formatted = I18n.format_number ~locale:"de" 1234567.89 in
    Alcotest.(check string) "german format" "1.234.567,89" formatted
  );

  "format currency usd", `Quick, (fun () ->
    let formatted = I18n.format_currency ~locale:"en" ~currency:"USD" 99.99 in
    Alcotest.(check string) "usd" "$99.99" formatted
  );

  "format currency eur", `Quick, (fun () ->
    let formatted = I18n.format_currency ~locale:"de" ~currency:"EUR" 99.99 in
    Alcotest.(check string) "eur" "99,99\u{a0}€" formatted
  );

  "format currency krw", `Quick, (fun () ->
    let formatted = I18n.format_currency ~locale:"ko" ~currency:"KRW" 10000. in
    Alcotest.(check string) "krw" "₩10,000" formatted
  );

  "zero has no sign", `Quick, (fun () ->
    Alcotest.(check string) "number" "0" (I18n.format_number (-0.0));
    Alcotest.(check string) "amount" "$0.00" (I18n.format_currency ~currency:"USD" (-0.004));
    Alcotest.(check string) "amount without cents" "₩0" (I18n.format_currency ~currency:"KRW" (-0.4))
  );

  "rounding carries", `Quick, (fun () ->
    let dollars amount = I18n.format_currency ~currency:"USD" amount in
    List.iter
      (fun (amount, expected) -> Alcotest.(check string) expected expected (dollars amount))
      [ (0.995, "$1.00"); (999.995, "$1,000.00"); (-9.999, "-$10.00"); (0.005, "$0.01"); (0.0049, "$0.00");
        (2.675, "$2.68"); (1e20, "$100,000,000,000,000,000,000.00") ]
  );

  "not a number", `Quick, (fun () ->
    Alcotest.(check (list string)) "numbers" ["NaN"; "∞"; "-∞"]
      (List.map (I18n.format_number ~locale:"en") [Float.nan; Float.infinity; Float.neg_infinity]);
    Alcotest.(check string) "amount" "-∞\u{a0}€" (I18n.format_currency ~locale:"de" ~currency:"EUR" Float.neg_infinity)
  );

  "each currency has its digits", `Quick, (fun () ->
    List.iter
      (fun (locale, currency, amount, expected) ->
        Alcotest.(check string) (locale ^ " " ^ currency) expected (I18n.format_currency ~locale ~currency amount))
      [ ("pl", "PLN", 0.1 +. 0.2, "0,30\u{a0}PLN"); ("pl", "PLN", 1234.5, "1234,50\u{a0}PLN");
        ("pt-BR", "BRL", 0.1 +. 0.2, "BRL\u{a0}0,30"); ("vi", "VND", 1234.5, "1.235\u{a0}VND");
        ("en", "KWD", 5., "KWD\u{a0}5.000"); ("en", "KWD", 0.0005, "KWD\u{a0}0.001");
        ("de", "CLF", 1234.5, "1.234,5000\u{a0}CLF"); ("sv", "SEK", 0.995, "1.00\u{a0}SEK") ]
  );

  "a currency code in any case", `Quick, (fun () ->
    let amount currency = I18n.format_currency ~currency 12.5 in
    Alcotest.(check (list string)) "with a symbol" ["$12.50"; "$12.50"] (List.map amount ["usd"; "Usd"]);
    Alcotest.(check string) "with its code" "PLN\u{a0}12.50" (amount "pln");
    Alcotest.(check string) "its digits" "ISK\u{a0}13" (amount "isk")
  );

  "a locale without a format", `Quick, (fun () ->
    (* en-GB writes the day first and es-MX 1,234.5, so the language alone
       does not decide. *)
    List.iter
      (fun locale ->
        Alcotest.(check string) (locale ^ " number") "-1234567.5" (I18n.format_number ~locale (-1234567.5));
        Alcotest.(check string) (locale ^ " amount") "1234.50\u{a0}EUR"
          (I18n.format_currency ~locale ~currency:"EUR" 1234.5);
        Alcotest.(check string) (locale ^ " date") "2024-01-05"
          (I18n.format_date ~locale ~year:2024 ~month:1 ~day:5 ()))
      ["en-GB"; "es-MX"; "de-AT"; "zh-TW"; "ar-EG"; "sv"; "eng"; "e"; ""]
  );

  "format date en", `Quick, (fun () ->
    let date ?locale () = I18n.format_date ?locale ~year:2024 ~month:1 ~day:5 () in
    Alcotest.(check string) "in the United States" "01/05/2024" (date ~locale:"en-US" ());
    (* A reader in London or in New York would misread the other order. *)
    Alcotest.(check string) "in English" "2024-01-05" (date ~locale:"en" ());
    Alcotest.(check string) "without a locale" "2024-01-05" (date ());
    let site = I18n.create () |> I18n.add_translations "en" [("hi", "Hi")] in
    let locale = I18n.detect_locale site "en-GB,en;q=0.9" in
    Alcotest.(check string) "for a British visitor of an English site" "2024-01-05" (date ~locale ())
  );

  "format date ko", `Quick, (fun () ->
    let formatted = I18n.format_date ~locale:"ko" ~year:2024 ~month:12 ~day:25 () in
    Alcotest.(check string) "ko date" "2024년 12월 25일" formatted
  );

  "format date de", `Quick, (fun () ->
    let formatted = I18n.format_date ~locale:"de" ~year:2024 ~month:12 ~day:25 () in
    Alcotest.(check string) "de date" "25.12.2024" formatted
  );
]

let () =
  Alcotest.run "I18n" [
    ("Basic", basic_tests);
    ("Translation", translation_tests);
    ("Arguments", argument_tests);
    ("Plural", plural_tests);
    ("Accept-Language", accept_language_tests);
    ("Negotiation", negotiation_tests);
    ("Translator", translator_tests);
    ("Locale Management", locale_management_tests);
    ("Formatting", formatting_tests);
  ]
