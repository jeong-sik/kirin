type locale = string
type key = string

(* {1 What can be wrong} *)

type problem =
  | Unreadable of string
  | Not_a_language_tag of string
  | Not_json of string
  | Not_an_object
  | Not_a_text of key
  | Unclosed_placeholder of key
  | Invisible_character of { key : key; character : Uchar.t }
  | Duplicate_key of key
  | Plural_without_other of key
  | Not_a_plural_form of key
  | No_plural_rule of key
  | No_translation_file

(* Not %S: it writes "한국어" as numbers. *)
let problem_to_string = function
  | Unreadable message -> message
  | Not_a_language_tag name ->
    Printf.sprintf {|"%s" is not a language tag like "ko" or "ko-KR"|} name
  | Not_json message -> "not JSON: " ^ message
  | Not_an_object -> "the file has to hold a JSON object"
  | Not_a_text key -> Printf.sprintf {|the value of "%s" is not a text|} key
  | Unclosed_placeholder key -> Printf.sprintf {|"%s" has a "{{" that is not closed|} key
  | Invisible_character { key; character } ->
    Printf.sprintf {|"%s" has the invisible character U+%04X in a placeholder|} key
      (Uchar.to_int character)
  | Duplicate_key key -> Printf.sprintf {|"%s" is there twice|} key
  | Plural_without_other key -> Printf.sprintf {|"%s" has plural forms, but not "other"|} key
  | Not_a_plural_form key ->
    Printf.sprintf {|"%s" stands next to plural forms, but is not the name of one|} key
  | No_plural_rule key ->
    Printf.sprintf {|"%s" has plural forms, and there is no plural rule for the language|} key
  | No_translation_file -> "there is no file such as ko.json in this directory"

let parse_phrase key text =
  match Phrase.parse text with
  | Ok phrase -> Ok phrase
  | Error Unclosed_placeholder -> Error (Unclosed_placeholder key)
  | Error (Invisible_character character) -> Error (Invisible_character { key; character })

(* A mistake in the program. The same one in a file is an [Error]. *)
let refuse caller problem =
  invalid_arg (Printf.sprintf "I18n.%s: %s" caller (problem_to_string problem))

let phrase_exn caller key text =
  match parse_phrase key text with Ok phrase -> phrase | Error problem -> refuse caller problem

let check_locale caller locale =
  if not (Language_tag.is_locale locale) then refuse caller (Not_a_language_tag locale)

let same_locale a b = Language_tag.compare a b = 0

(* {1 The catalogue} *)

module Locale_map = Map.Make (struct
  type t = locale

  let compare = Language_tag.compare
end)

module Key_map = Map.Make (String)

type plural_category = Plural_rules.category = Zero | One | Two | Few | Many | Other

let plural_category locale count =
  Option.map (fun rule -> rule count) (Plural_rules.for_locale locale)

type message =
  | Plain of Phrase.t
  | Plural of {
      rule : int -> plural_category;  (* of the language of the text *)
      forms : (plural_category * Phrase.t) list;
      other : Phrase.t;
    }

type entry = { messages : message Key_map.t; fallback : locale option }
type t = { default_locale : locale; entries : entry Locale_map.t }

let create ?(default_locale = "en") () =
  check_locale "create" default_locale;
  { default_locale; entries = Locale_map.empty }

let update locale change t =
  let entry =
    match Locale_map.find_opt locale t.entries with
    | Some entry -> entry
    | None -> { messages = Key_map.empty; fallback = None }
  in
  { t with entries = Locale_map.add locale (change entry) t.entries }

let add_messages locale messages t =
  let newest _key _old added = Some added in
  update locale
    (fun entry -> { entry with messages = Key_map.union newest entry.messages messages })
    t

let add_translations locale pairs t =
  check_locale "add_translations" locale;
  let message (key, text) = (key, Plain (phrase_exn "add_translations" key text)) in
  add_messages locale (Key_map.of_seq (Seq.map message (List.to_seq pairs))) t

let category_name = function
  | Zero -> "zero"
  | One -> "one"
  | Two -> "two"
  | Few -> "few"
  | Many -> "many"
  | Other -> "other"

let form_key key category = key ^ "." ^ category_name category

let add_plural locale ~key ?zero ?one ?two ?few ?many ~other t =
  check_locale "add_plural" locale;
  match Plural_rules.for_locale locale with
  | None -> invalid_arg (Printf.sprintf "I18n.add_plural: no plural rule for the language of %S" locale)
  | Some rule ->
    let phrase category = phrase_exn "add_plural" (form_key key category) in
    let given (category, text) = Option.map (fun text -> (category, phrase category text)) text in
    let forms =
      List.filter_map given [ (Zero, zero); (One, one); (Two, two); (Few, few); (Many, many) ]
    in
    let other = phrase Other other in
    add_messages locale (Key_map.singleton key (Plural { rule; forms; other })) t

let set_fallback ~locale ~fallback t =
  check_locale "set_fallback" locale;
  check_locale "set_fallback" fallback;
  if same_locale locale fallback then
    invalid_arg (Printf.sprintf "I18n.set_fallback: locale %S cannot fall back to itself" locale);
  (* Only this function makes links, and it refuses one that closes a cycle.
     So the walk ends, here and in [find_message]. *)
  let rec reaches_locale from =
    same_locale from locale
    ||
    match Locale_map.find_opt from t.entries with
    | Some { fallback = Some next; messages = _ } -> reaches_locale next
    | Some { fallback = None; messages = _ } | None -> false
  in
  if reaches_locale fallback then
    invalid_arg
      (Printf.sprintf "I18n.set_fallback: %S -> %S would create a fallback cycle" locale fallback);
  update locale (fun entry -> { entry with fallback = Some fallback }) t

let available_locales t = List.map fst (Locale_map.bindings t.entries)
let has_locale locale t = Locale_map.mem locale t.entries

(* {1 Loading from files} *)

type load_error = { path : string; problem : problem }

let load_error_to_string { path; problem } = path ^ ": " ^ problem_to_string problem

let ( let* ) = Result.bind

let parse_json text =
  (* RFC 8259 section 8.1; the parser does not check it. *)
  if not (String.is_valid_utf_8 text) then Error (Not_json "the text is not UTF-8")
  else
    match Yojson.Safe.from_string (Byte_order_mark.strip text) with
    | json -> Ok json
    | exception Yojson.Json_error message -> Error (Not_json message)

let category_of_name name =
  List.find_opt
    (fun category -> category_name category = name)
    [ Zero; One; Two; Few; Many; Other ]

(* The plural forms, or [None] for a group. Nobody has "one" and "other" in one group by
   chance, so a name next to them that is no plural category is a mistake. *)
let plural_forms key fields =
  let form (name, value) =
    match category_of_name name with
    | Some category -> Either.Left (category, value)
    | None -> Either.Right name
  in
  let is_other (category, _) = category = Other in
  match List.partition_map form fields with
  | [], _ -> Ok None
  | forms, [] -> Ok (Some forms)
  | forms, name :: _ ->
    if List.exists is_other forms && not (List.for_all is_other forms) then
      Error (Not_a_plural_form (key ^ "." ^ name))
    else Ok None

let plural_of_forms ~rule key forms =
  let* forms =
    List.fold_left
      (fun forms (category, (value : Yojson.Safe.t)) ->
        let* forms = forms in
        let form_key = form_key key category in
        match value with
        | `String _ when List.mem_assoc category forms -> Error (Duplicate_key form_key)
        | `String text ->
          let* phrase = parse_phrase form_key text in
          Ok ((category, phrase) :: forms)
        | _ -> Error (Not_a_text form_key))
      (Ok []) forms
  in
  match (rule, List.assoc_opt Other forms) with
  | _, None -> Error (Plural_without_other key)
  | None, Some _ -> Error (No_plural_rule key)
  | Some rule, Some other -> Ok (Plural { rule; forms; other })

let rec add_value ~rule key (value : Yojson.Safe.t) messages =
  let add message =
    if Key_map.mem key messages then Error (Duplicate_key key)
    else Ok (Key_map.add key message messages)
  in
  match value with
  | `String text ->
    let* phrase = parse_phrase key text in
    add (Plain phrase)
  | `Assoc fields -> (
    let* forms = plural_forms key fields in
    match forms with
    | Some forms -> Result.bind (plural_of_forms ~rule key forms) add
    | None -> add_fields ~rule ~prefix:(key ^ ".") fields messages)
  | _ -> Error (Not_a_text key)

and add_fields ~rule ~prefix fields messages =
  List.fold_left
    (fun messages (name, value) -> Result.bind messages (add_value ~rule (prefix ^ name) value))
    (Ok messages) fields

(* [read path], with the errors of the file system as a [problem]. *)
let reading read path =
  match read path with
  | content -> Ok content
  | exception Sys_error message -> Error (Unreadable message)
  | exception (Eio.Io _ as error) -> Error (Unreadable (Printexc.to_string error))

let load_json ~locale ~path t =
  let messages =
    let* () = if Language_tag.is_locale locale then Ok () else Error (Not_a_language_tag locale) in
    let* text = reading Fs_compat.load path in
    let* json = parse_json text in
    match json with
    | `Assoc fields ->
      add_fields ~rule:(Plural_rules.for_locale locale) ~prefix:"" fields Key_map.empty
    | _ -> Error Not_an_object
  in
  match messages with
  | Ok messages -> Ok (add_messages locale messages t)
  | Error problem -> Error { path; problem }

let json_suffix = ".json"

let load_directory ~path t =
  let load t name =
    let* t = t in
    load_json ~locale:(Filename.chop_suffix name json_suffix) ~path:(Filename.concat path name) t
  in
  match reading Fs_compat.readdir path with
  | Error problem -> Error { path; problem }
  | Ok names -> (
    match List.filter (fun name -> Filename.check_suffix name json_suffix) names with
    | [] -> Error { path; problem = No_translation_file }
    | files -> List.fold_left load (Ok t) (List.sort String.compare files))

(* {1 Translation} *)

let find_message t locale key =
  let rec find locale =
    match Locale_map.find_opt locale t.entries with
    | None -> None
    | Some { messages; fallback } -> (
      match Key_map.find_opt key messages with
      | Some message -> Some message
      | None -> Option.bind fallback find)
  in
  match find locale with Some message -> Some message | None -> find t.default_locale

let translate t ~locale ?(args = []) ?count key =
  match find_message t locale key with
  | None -> key
  | Some message ->
    let phrase =
      match (message, count) with
      | Plain phrase, _ -> phrase
      | Plural { other; _ }, None -> other
      | Plural { rule; forms; other }, Some count ->
        Option.value (List.assoc_opt (rule count) forms) ~default:other
    in
    (* The first value of a name counts, so the caller's own "count" does. *)
    let count = Option.map (fun count -> ("count", string_of_int count)) count in
    Phrase.fill phrase (args @ Option.to_list count)

type translator = key -> ?args:(string * string) list -> ?count:int -> unit -> string

let translator t ~locale key ?args ?count () = translate t ~locale ?args ?count key

(* {1 The language of a request} *)

let parse_accept_language = Language_tag.ranges

let detect_locale t header =
  Language_tag.choose ~available:(available_locales t) ~default:t.default_locale header

let translator_for_header t header =
  let locale =
    match header with None -> t.default_locale | Some header -> detect_locale t header
  in
  translator t ~locale

(* {1 Numbers, money and dates} *)

let format_number ?(locale = "en") n = Locale_format.number ~locale n

let format_currency ?(locale = "en") ~currency amount =
  Locale_format.currency ~locale ~currency amount

let format_date ?(locale = "en") ~year ~month ~day () = Locale_format.date ~locale ~year ~month ~day
