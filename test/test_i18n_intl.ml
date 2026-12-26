(** I18n against the tables that Intl printed (see [Intl_tables]). *)

module I18n = Kirin.I18n
open Alcotest

let words = String.split_on_char ' '

(* Every code of two and of three letters. *)
let letters = List.init 26 (fun i -> String.make 1 (Char.chr (Char.code 'a' + i)))
let one_more_letter codes = List.concat_map (fun code -> List.map (( ^ ) code) letters) codes
let two_letters = one_more_letter letters
let three_letters = one_more_letter two_letters

(* {1 Plural rules} *)

let letter : I18n.plural_category -> char = function
  | Zero -> 'z'
  | One -> 'o'
  | Two -> 't'
  | Few -> 'f'
  | Many -> 'm'
  | Other -> 'x'

let categories language counts =
  let letter_of count =
    match I18n.plural_category language count with
    | Some category -> letter category
    | None -> failf "no rule for %s" language
  in
  String.of_seq (Seq.map letter_of (List.to_seq counts))

let test_plural_rules () =
  let small_counts = List.init 1000 Fun.id in
  List.iter
    (fun (languages, first_200, large) ->
      let small =
        String.init 1000 (fun n -> first_200.[if n < 200 then n else 100 + (n mod 100)])
      in
      List.iter
        (fun language ->
          check string (language ^ ", 0 to 999") small (categories language small_counts);
          check string (language ^ ", large") large (categories language Intl_tables.large_counts);
          check string (language ^ ", negative") small
            (categories language (List.map Int.neg small_counts)))
        (words languages))
    Intl_tables.plurals

(* Every language with a rule is in the table. *)
let test_no_unchecked_rule () =
  let checked = List.concat_map (fun (languages, _, _) -> words languages) Intl_tables.plurals in
  let codes = two_letters @ three_letters in
  check (list string) "codes of two and three letters"
    (List.filter (fun code -> List.mem code checked) codes)
    (List.filter (fun code -> I18n.plural_category code 1 <> None) codes);
  List.iter
    (fun locale -> check bool locale true (I18n.plural_category locale 1 = None))
    [ ""; "e"; "root"; "x-en"; "*"; "en_US" ]

let test_plural_rule_of_a_tag () =
  let category locale count = Option.map letter (I18n.plural_category locale count) in
  List.iter
    (fun (locale, count, expected) ->
      check (option char) (Printf.sprintf "%s %d" locale count) (Some expected) (category locale count))
    [ ("EN-us", 1, 'o'); ("zh-Hant-TW", 1, 'x'); ("pt-pt", 0, 'x'); ("PT-BR", 0, 'o'); ("pt-AO", 0, 'o');
      ("ar-EG", 2, 't'); ("sr-Latn-RS", 3, 'f') ]

(* {1 Scripts} *)

let catalogue_of locales =
  List.fold_left
    (fun catalogue locale -> I18n.add_translations locale [] catalogue)
    (I18n.create ()) locales

(* Of a catalogue with a language in all its scripts, each region finds its own. *)
let test_likely_scripts () =
  List.iter
    (fun (language, usual, others) ->
      let written_in script = language ^ "-" ^ script in
      let catalogue =
        catalogue_of ("en" :: written_in usual :: List.map (fun (script, _) -> written_in script) others)
      in
      check string language (written_in usual) (I18n.detect_locale catalogue language);
      List.iter
        (fun region ->
          let uses_it (_, regions) = List.mem region (words regions) in
          let script = match List.find_opt uses_it others with Some (script, _) -> script | None -> usual in
          let tag = language ^ "-" ^ region in
          check string tag (written_in script) (I18n.detect_locale catalogue tag))
        (words Intl_tables.regions))
    Intl_tables.scripts

let test_no_unchecked_script () =
  let in_table = List.map (fun (language, _, _) -> language) Intl_tables.scripts in
  let scripts =
    List.concat_map (fun (_, usual, others) -> usual :: List.map fst others) Intl_tables.scripts
    |> List.sort_uniq String.compare
  in
  List.iter
    (fun language ->
      if language <> "en" && not (List.mem language in_table) then
        let catalogue = catalogue_of ("en" :: List.map (fun script -> language ^ "-" ^ script) scripts) in
        check string language "en" (I18n.detect_locale catalogue (language ^ "-FR")))
    (two_letters @ three_letters)

(* {1 Numbers, money and dates} *)

let test_formats () =
  List.iter
    (fun (locales, numbers, amounts, dates) ->
      List.iter
        (fun locale ->
          check (list string) (locale ^ " numbers") numbers
            (List.map (I18n.format_number ~locale) Intl_tables.numbers);
          List.iter2
            (fun currency expected ->
              check (list string) (locale ^ " " ^ currency) expected
                (List.map (I18n.format_currency ~locale ~currency) Intl_tables.amounts))
            Intl_tables.currencies amounts;
          (* "en" does not tell whether the day or the month comes first. CLDR
             writes its dates as in the United States, kirin as ISO 8601. *)
          let iso_8601 (year, month, day) = Printf.sprintf "%04d-%02d-%02d" year month day in
          let dates = if locale = "en" then List.map iso_8601 Intl_tables.dates else dates in
          check (list string) (locale ^ " dates") dates
            (List.map
               (fun (year, month, day) -> I18n.format_date ~locale ~year ~month ~day ())
               Intl_tables.dates))
        (words locales))
    Intl_tables.formats

(* Every code from AAA to ZZZ, with the digits of an amount that needs none. *)
let test_currency_digits () =
  let expected code =
    let has_it (_, codes) = List.mem code (words codes) in
    match List.find_opt has_it Intl_tables.currency_digits with
    | Some (0, _) -> "1"
    | Some (digits, _) -> "1." ^ String.make digits '0'
    | None -> "1.00"
  in
  List.iter
    (fun code ->
      let code = String.uppercase_ascii code in
      check string code (expected code ^ "\u{a0}" ^ code) (I18n.format_currency ~locale:"" ~currency:code 1.))
    three_letters

let () =
  run "I18n and Intl"
    [
      ( "plural rules",
        [
          test_case "0 to 1000 and large numbers" `Quick test_plural_rules;
          test_case "no rule without a reference" `Quick test_no_unchecked_rule;
          test_case "region, script and case" `Quick test_plural_rule_of_a_tag;
        ] );
      ( "scripts",
        [
          test_case "every region" `Quick test_likely_scripts;
          test_case "no script without a reference" `Quick test_no_unchecked_script;
        ] );
      ( "formats",
        [
          test_case "numbers, money and dates" `Quick test_formats;
          test_case "digits of all currencies" `Quick test_currency_digits;
        ] );
    ]
