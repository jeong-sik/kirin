(** Loading translation files *)

module I18n = Kirin.I18n
open Alcotest

(* A new directory with these files, for the time of [f]. *)
let with_files files f =
  let dir = Filename.temp_dir "kirin-i18n" "" in
  let paths = List.map (fun (name, _) -> Filename.concat dir name) files in
  Fun.protect
    ~finally:(fun () ->
      List.iter Sys.remove paths;
      Sys.rmdir dir)
    (fun () ->
      List.iter2
        (fun path (_, text) ->
          Out_channel.with_open_bin path (fun channel -> Out_channel.output_string channel text))
        paths files;
      f dir)

let loaded = function
  | Ok catalogue -> catalogue
  | Error error -> failf "refused: %s" (I18n.load_error_to_string error)

(* [text] as the English file. *)
let load_text ?(locale = "en") text =
  with_files [ ("texts.json", text) ] (fun dir ->
    I18n.load_json ~locale ~path:(Filename.concat dir "texts.json") (I18n.create ()))

let english catalogue ?count key = I18n.translate catalogue ~locale:"en" ?count key

(* {1 The format} *)

let test_format () =
  let catalogue =
    loaded
      (load_text
         {|{
             "title": "Shop",
             "nav": { "home": "Home", "user": { "logout": "Log \"out\"" }, "empty": {} },
             "nav.cart": "Cart",
             "items": { "one": "{{count}} item", "other": "{{count}} items" },
             "cart": { "days": { "one": "a day", "other": "{{count}} days" } },
             "greeting": "\ud55c\uae00 한글"
           }|})
  in
  List.iter
    (fun (key, expected) -> check string key expected (english catalogue key))
    [ ("title", "Shop"); ("nav.home", "Home"); ("nav.user.logout", {|Log "out"|}); ("nav.cart", "Cart");
      ("greeting", "한글 한글"); ("nav", "nav"); ("nav.empty", "nav.empty") ];
  check string "one" "1 item" (english catalogue ~count:1 "items");
  check string "other" "2 items" (english catalogue ~count:2 "items");
  check string "forms in a group" "a day" (english catalogue ~count:1 "cart.days")

let test_group_or_forms () =
  (* "other" is a usual name for a choice, too. *)
  let catalogue = loaded (load_text {|{ "gender": { "female": "F", "male": "M", "other": "X" } }|}) in
  check string "a group" "X" (english catalogue "gender.other");
  (* A misspelt "other" cannot be told from a group. *)
  let catalogue = loaded (load_text {|{ "items": { "one": "an item", "othr": "items" } }|}) in
  check string "without other" "items" (english catalogue "items.othr");
  let catalogue = loaded (load_text ~locale:"ko" {|{ "items": { "other": "{{count}}개" } }|}) in
  check string "forms" "3개" (I18n.translate catalogue ~locale:"ko" ~count:3 "items");
  (* The file itself is always a group. *)
  let catalogue = loaded (load_text {|{ "one": "One", "two": "Two" }|}) in
  check string "the file" "Two" (english catalogue "two")

let test_all_forms () =
  let catalogue =
    loaded
      (load_text ~locale:"ar"
         {|{"n": {"zero": "z", "one": "o", "two": "t", "few": "f", "many": "m", "other": "x"}}|})
  in
  check (list string) "each number its form" [ "z"; "o"; "t"; "f"; "m"; "x" ]
    (List.map
       (fun count -> I18n.translate catalogue ~locale:"ar" ~count "n")
       [ 0; 1; 2; 3; 11; 100 ])

let test_replaces () =
  let before =
    I18n.create () |> I18n.add_translations "en" [ ("title", "Old"); ("footer", "Footer") ]
  in
  with_files [ ("en.json", {|{ "title": "New" }|}) ] (fun dir ->
    let after = loaded (I18n.load_directory ~path:dir before) in
    check string "replaced" "New" (english after "title");
    check string "kept" "Footer" (english after "footer");
    check string "the old catalogue" "Old" (english before "title"))

let test_directory () =
  with_files
    [ ("ko.json", {|{ "hi": "안녕" }|}); ("en.json", {|{ "hi": "Hi" }|}); ("pt-BR.json", {|{ "hi": "Oi" }|});
      ("README.md", "# not a locale"); (".DS_Store", "\000\001") ]
    (fun dir ->
      let catalogue = loaded (I18n.load_directory ~path:dir (I18n.create ())) in
      check (list string) "locales" [ "en"; "ko"; "pt-BR" ] (I18n.available_locales catalogue);
      check (list string) "texts" [ "Hi"; "안녕"; "Oi" ]
        (List.map (fun locale -> I18n.translate catalogue ~locale "hi") [ "en"; "ko"; "pt-BR" ]))

(* {1 Mistakes} *)

let refused name = function
  | Ok _ -> failf "%s: accepted" name
  | Error (error : I18n.load_error) -> error

let load_error = testable (Fmt.of_to_string I18n.load_error_to_string) ( = )

let invisible key character = I18n.Invisible_character { key; character = Uchar.of_int character }

let test_mistakes () =
  List.iter
    (fun (text, problem) ->
      with_files [ ("en.json", text) ] (fun dir ->
        let path = Filename.concat dir "en.json" in
        check load_error text { path; problem }
          (refused text (I18n.load_directory ~path:dir (I18n.create ())))))
    [ ({|["a"]|}, I18n.Not_an_object);
      ({|"a"|}, Not_an_object);
      ({|{ "year": 2024 }|}, Not_a_text "year");
      ({|{ "a": "x", "nav": { "home": null } }|}, Not_a_text "nav.home");
      ({|{ "nav": { "links": ["a"] } }|}, Not_a_text "nav.links");
      ({|{ "on": true }|}, Not_a_text "on");
      ({|{ "n": { "one": 1, "other": "x" } }|}, Not_a_text "n.one");
      ({|{ "n": { "one": { "a": "b" }, "other": "x" } }|}, Not_a_text "n.one");
      ({|{ "hi": "Hello {{name" }|}, Unclosed_placeholder "hi");
      ({|{ "nav": { "home": "{{a {{b}}" } }|}, Unclosed_placeholder "nav.home");
      ({|{ "n": { "one": "{{count} item", "other": "{{count}} items" } }|}, Unclosed_placeholder "n.one");
      ({|{ "n": { "one": "an item", "other": "{{" } }|}, Unclosed_placeholder "n.other");
      ("{ \"hi\": \"Bonjour {{\u{a0}name\u{a0}}}\" }", invisible "hi" 0xa0);
      ({|{ "hi": "Hello {{name\u200b}}" }|}, invisible "hi" 0x200b);
      ("{ \"n\": { \"one\": \"{{\u{202f}count}} item\", \"other\": \"\" } }", invisible "n.one" 0x202f);
      ({|{ "a": "x", "a": "y" }|}, Duplicate_key "a");
      ({|{ "nav": { "home": "x" }, "nav.home": "y" }|}, Duplicate_key "nav.home");
      ({|{ "n": { "one": "x", "one": "y", "other": "z" } }|}, Duplicate_key "n.one");
      ({|{ "cart": { "n": { "one": "x", "few": "y" } } }|}, Plural_without_other "cart.n");
      ({|{ "n": { "one": "x", "other": "y", "=0": "z" } }|}, Not_a_plural_form "n.=0");
      ({|{ "cart": { "n": { "fwe": "x", "one": "y", "other": "z" } } }|}, Not_a_plural_form "cart.n.fwe");
      ({|{ "n": { "one": "x", "other": "y", "tip": { "a": "b" } } }|}, Not_a_plural_form "n.tip") ]

let test_broken_json () =
  List.iter
    (fun text ->
      match refused text (load_text text) with
      | { problem = Not_json _; path } -> check string "path" "texts.json" (Filename.basename path)
      | error -> failf "%S: %s" text (I18n.load_error_to_string error))
    [ ""; "{"; {|{ "a": "x", }|}; {|{ "a": "x" } }|}; {|{ "a": }|};
      (* "한" as Windows saves it in code page 949. *)
      "{ \"a\": \"\xc7\xd1\" }" ]

(* Editors on Windows write U+FEFF at the start of a file. *)
let test_byte_order_mark () =
  let catalogue = loaded (load_text "\u{feff}{ \"hi\": \"\u{feff}Hi\" }") in
  check string "only the first one" "\u{feff}Hi" (english catalogue "hi");
  match refused "two" (load_text "\u{feff}\u{feff}{}") with
  | { problem = Not_json _; path = _ } -> ()
  | error -> fail (I18n.load_error_to_string error)

let test_language_without_a_rule () =
  let forms = {|{ "n": { "one": "x", "other": "y" } }|} in
  (match refused forms (load_text ~locale:"tlh" forms) with
   | { problem = No_plural_rule "n"; path = _ } -> ()
   | error -> fail (I18n.load_error_to_string error));
  let catalogue = loaded (load_text ~locale:"tlh" {|{ "hi": "nuqneH" }|}) in
  check string "texts without a number" "nuqneH" (I18n.translate catalogue ~locale:"tlh" "hi")

let test_file_names () =
  List.iter
    (fun locale ->
      let file = locale ^ ".json" in
      with_files [ ("en.json", "{}"); (file, "{}") ] (fun dir ->
        check load_error file
          { path = Filename.concat dir file; problem = Not_a_language_tag locale }
          (refused file (I18n.load_directory ~path:dir (I18n.create ())))))
    [ "ko_KR"; "english"; "common"; "index"; "translation" ]

(* A wrong path, or one directory for each language: no visitor would see a text. *)
let test_directory_without_files () =
  List.iter
    (fun files ->
      with_files files (fun dir ->
        check load_error "no file" { path = dir; problem = No_translation_file }
          (refused "no file" (I18n.load_directory ~path:dir (I18n.create ())))))
    [ []; [ ("README.md", "") ]; [ ("en.JSON", "{}"); ("ko.yaml", "") ] ]

let check_unreadable path = function
  | Ok _ -> failf "%s: accepted" path
  | Error { I18n.path = found; problem = Unreadable _ } -> check string "path" path found
  | Error error -> fail (I18n.load_error_to_string error)

let check_files_that_are_not_there () =
  with_files [] (fun dir ->
    let missing = Filename.concat dir "ko.json" in
    check_unreadable missing (I18n.load_json ~locale:"ko" ~path:missing (I18n.create ()));
    check_unreadable missing (I18n.load_directory ~path:missing (I18n.create ()));
    check_unreadable dir (I18n.load_json ~locale:"ko" ~path:dir (I18n.create ())))

let test_error_text () =
  List.iter
    (fun (problem, expected) ->
      check string expected ("locales/ko.json: " ^ expected)
        (I18n.load_error_to_string { path = "locales/ko.json"; problem }))
    [ (I18n.Unreadable "No such file or directory", "No such file or directory");
      (Not_a_language_tag "ko_KR", {|"ko_KR" is not a language tag like "ko" or "ko-KR"|});
      (Not_json "Unexpected end of input", "not JSON: Unexpected end of input");
      (Not_an_object, "the file has to hold a JSON object");
      (Not_a_text "nav.home", {|the value of "nav.home" is not a text|});
      (Not_a_text "장바구니.제목", {|the value of "장바구니.제목" is not a text|});
      (Unclosed_placeholder "items.one", {|"items.one" has a "{{" that is not closed|});
      (invisible "hi" 0xa0, {|"hi" has the invisible character U+00A0 in a placeholder|});
      (Duplicate_key "nav.home", {|"nav.home" is there twice|});
      (Plural_without_other "items", {|"items" has plural forms, but not "other"|});
      (Not_a_plural_form "items.=0", {|"items.=0" stands next to plural forms, but is not the name of one|});
      (No_translation_file, "there is no file such as ko.json in this directory");
      (No_plural_rule "items", {|"items" has plural forms, and there is no plural rule for the language|}) ]

(* The last case, because [Fs_compat.set_fs] cannot be undone. *)
let test_with_eio () =
  Eio_main.run (fun env ->
    Kirin.Fs_compat.set_fs (Eio.Stdenv.fs env);
    test_directory ();
    test_file_names ();
    test_directory_without_files ();
    check_files_that_are_not_there ())

let () =
  run "I18n files"
    [
      ( "format",
        [
          test_case "texts, groups and plural forms" `Quick test_format;
          test_case "a group or plural forms" `Quick test_group_or_forms;
          test_case "all plural forms" `Quick test_all_forms;
          test_case "a file replaces earlier texts" `Quick test_replaces;
          test_case "one file per locale" `Quick test_directory;
          test_case "byte order mark" `Quick test_byte_order_mark;
        ] );
      ( "mistakes",
        [
          test_case "path and key" `Quick test_mistakes;
          test_case "broken JSON" `Quick test_broken_json;
          test_case "plural forms without a rule" `Quick test_language_without_a_rule;
          test_case "file name that is no locale" `Quick test_file_names;
          test_case "directory without a file" `Quick test_directory_without_files;
          test_case "missing file or directory" `Quick check_files_that_are_not_there;
          test_case "error text" `Quick test_error_text;
        ] );
      ("eio", [ test_case "with the Eio file system" `Quick test_with_eio ]);
    ]
