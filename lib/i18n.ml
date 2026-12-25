type locale = string
type key = string

(* {1 Language tags} *)

(* RFC 4647 section 2.1: 1*8ALPHA *("-" 1*8alphanum) *)
let is_language_tag text =
  let is_letter = function 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false in
  let is_digit = function '0' .. '9' -> true | _ -> false in
  let is_part allowed part =
    part <> "" && String.length part <= 8 && String.for_all allowed part
  in
  match String.split_on_char '-' text with
  | language :: rest ->
    is_part is_letter language
    && List.for_all (is_part (fun c -> is_letter c || is_digit c)) rest
  | [] -> false

let check_locale caller locale =
  if not (is_language_tag locale) then
    invalid_arg
      (Printf.sprintf "I18n.%s: %S is not a language tag like \"ko\" or \"ko-KR\"" caller locale)

(* Tags that differ only in the case of letters are the same tag. *)
let compare_locales a b = String.compare (String.lowercase_ascii a) (String.lowercase_ascii b)
let same_locale a b = compare_locales a b = 0

(* {1 The catalogue} *)

module Locale_map = Map.Make (struct
  type t = locale

  let compare = compare_locales
end)

module Key_map = Map.Make (String)

type plural_category = Plural_rules.category = Zero | One | Two | Few | Many | Other

let plural_category locale count =
  Option.map (fun rule -> rule count) (Plural_rules.for_locale locale)

type message =
  | Plain of string
  | Plural of {
      rule : int -> plural_category;  (* of the language of the text *)
      forms : (plural_category * string) list;
      other : string;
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
  add_messages locale
    (Key_map.of_seq (Seq.map (fun (key, text) -> (key, Plain text)) (List.to_seq pairs)))
    t

let add_plural locale ~key ?zero ?one ?two ?few ?many ~other t =
  check_locale "add_plural" locale;
  match Plural_rules.for_locale locale with
  | None -> invalid_arg (Printf.sprintf "I18n.add_plural: no plural rule for the language of %S" locale)
  | Some rule ->
    let given (category, text) = Option.map (fun text -> (category, text)) text in
    let forms =
      List.filter_map given [ (Zero, zero); (One, one); (Two, two); (Few, few); (Many, many) ]
    in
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

type problem =
  | Unreadable of string
  | Not_a_language_tag of string
  | Not_json of string
  | Not_an_object
  | Not_a_text of key
  | Duplicate_key of key
  | Plural_without_other of key
  | No_plural_rule of key

type load_error = { path : string; problem : problem }

let load_error_to_string { path; problem } =
  let problem =
    match problem with
    | Unreadable message -> message
    | Not_a_language_tag name ->
      Printf.sprintf "%S is not a language tag like \"ko\" or \"ko-KR\"" name
    | Not_json message -> "not JSON: " ^ message
    | Not_an_object -> "the file has to hold a JSON object"
    | Not_a_text key -> Printf.sprintf "the value of %S is not a text" key
    | Duplicate_key key -> Printf.sprintf "%S is there twice" key
    | Plural_without_other key -> Printf.sprintf "%S has plural forms, but not \"other\"" key
    | No_plural_rule key ->
      Printf.sprintf "%S has plural forms, and there is no plural rule for the language" key
  in
  path ^ ": " ^ problem

let ( let* ) = Result.bind

let parse_json text =
  (* RFC 8259 section 8.1; the parser does not check it. *)
  if not (String.is_valid_utf_8 text) then Error (Not_json "the text is not UTF-8")
  else
    match Yojson.Safe.from_string text with
    | json -> Ok json
    | exception Yojson.Json_error message -> Error (Not_json message)

let category_of_name = function
  | "zero" -> Some Zero
  | "one" -> Some One
  | "two" -> Some Two
  | "few" -> Some Few
  | "many" -> Some Many
  | "other" -> Some Other
  | _ -> None

(* The plural forms, if all names are plural categories. *)
let plural_forms fields =
  let form (name, value) = Option.map (fun category -> (category, name, value)) (category_of_name name) in
  let forms = List.filter_map form fields in
  if fields <> [] && List.length forms = List.length fields then Some forms else None

let plural_of_forms ~rule key forms =
  let* forms =
    List.fold_left
      (fun forms (category, name, (value : Yojson.Safe.t)) ->
        let* forms = forms in
        match value with
        | `String _ when List.mem_assoc category forms -> Error (Duplicate_key (key ^ "." ^ name))
        | `String text -> Ok ((category, text) :: forms)
        | _ -> Error (Not_a_text (key ^ "." ^ name)))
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
  | `String text -> add (Plain text)
  | `Assoc fields -> (
    match plural_forms fields with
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
    let* () = if is_language_tag locale then Ok () else Error (Not_a_language_tag locale) in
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
  match reading Fs_compat.readdir path with
  | Error problem -> Error { path; problem }
  | Ok names ->
    let load t name =
      let* t = t in
      load_json ~locale:(Filename.chop_suffix name json_suffix) ~path:(Filename.concat path name) t
    in
    List.filter (fun name -> Filename.check_suffix name json_suffix) names
    |> List.sort String.compare
    |> List.fold_left load (Ok t)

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
    let text =
      match (message, count) with
      | Plain text, _ -> text
      | Plural { other; _ }, None -> other
      | Plural { rule; forms; other }, Some count ->
        Option.value (List.assoc_opt (rule count) forms) ~default:other
    in
    (* The first value of a name counts, so the caller's own "count" does. *)
    let count = Option.map (fun count -> ("count", string_of_int count)) count in
    Template.interpolate text (args @ Option.to_list count)

type translator = key -> ?args:(string * string) list -> ?count:int -> unit -> string

let translator t ~locale key ?args ?count () = translate t ~locale ?args ?count key

(** {1 Locale Detection} *)

(** Parse Accept-Language header *)
let parse_accept_language header =
  (* Parse "en-US,en;q=0.9,ko;q=0.8" format *)
  let parts = String.split_on_char ',' header in
  let parse_part part =
    let part = String.trim part in
    match String.split_on_char ';' part with
    | [] -> None
    | locale :: rest ->
      let quality = match rest with
        | [] -> 1.0
        | q :: _ ->
          let q = String.trim q in
          if String.length q > 2 && String.sub q 0 2 = "q=" then
            try float_of_string (String.sub q 2 (String.length q - 2))
            with Failure _ -> 1.0
          else 1.0
      in
      Some (String.trim locale, quality)
  in
  let parsed = List.filter_map parse_part parts in
  let sorted = List.sort (fun (_, q1) (_, q2) -> compare q2 q1) parsed in
  List.map fst sorted

(** Detect best locale from Accept-Language header *)
let detect_locale t accept_language =
  let requested = parse_accept_language accept_language in
  let available = available_locales t in
  let normalize s =
    String.lowercase_ascii (String.sub s 0 (min 2 (String.length s)))
  in
  let find_match req =
    (* Try exact match first *)
    if List.mem req available then Some req
    else
      (* Try language-only match *)
      let lang = normalize req in
      List.find_opt (fun a -> normalize a = lang) available
  in
  match List.find_map find_match requested with
  | Some locale -> locale
  | None -> t.default_locale

let translator_for_header t header =
  let locale =
    match header with None -> t.default_locale | Some header -> detect_locale t header
  in
  translator t ~locale

(** {1 Utilities} *)

(** Format number according to locale (basic) *)
let format_number ?(locale = "en") n =
  let s = string_of_float n in
  let s = if String.get s (String.length s - 1) = '.' then
    String.sub s 0 (String.length s - 1)
  else s in
  let separator = match String.sub locale 0 (min 2 (String.length locale)) with
    | "de" | "fr" | "es" | "it" | "pt" | "ru" -> "."
    | _ -> ","
  in
  let decimal_sep = match String.sub locale 0 (min 2 (String.length locale)) with
    | "de" | "fr" | "es" | "it" | "pt" | "ru" -> ","
    | _ -> "."
  in
  (* Simple thousands separator insertion *)
  let parts = String.split_on_char '.' s in
  match parts with
  | [int_part] ->
    let len = String.length int_part in
    let buf = Buffer.create (len + len / 3) in
    String.iteri (fun i c ->
      if i > 0 && (len - i) mod 3 = 0 then Buffer.add_string buf separator;
      Buffer.add_char buf c
    ) int_part;
    Buffer.contents buf
  | [int_part; frac_part] ->
    let len = String.length int_part in
    let buf = Buffer.create (len + len / 3 + String.length frac_part + 1) in
    String.iteri (fun i c ->
      if i > 0 && (len - i) mod 3 = 0 then Buffer.add_string buf separator;
      Buffer.add_char buf c
    ) int_part;
    Buffer.add_string buf decimal_sep;
    Buffer.add_string buf frac_part;
    Buffer.contents buf
  | _ -> s

(** Format currency (basic) *)
let format_currency ?(locale = "en") ~currency amount =
  let formatted = format_number ~locale amount in
  match currency with
  | "USD" -> "$" ^ formatted
  | "EUR" -> formatted ^ " €"
  | "GBP" -> "£" ^ formatted
  | "JPY" -> "¥" ^ formatted
  | "KRW" -> "₩" ^ formatted
  | "CNY" -> "¥" ^ formatted
  | c -> formatted ^ " " ^ c

(** Format date (basic ISO format) *)
let format_date ?(locale = "en") ~year ~month ~day () =
  let lang = String.sub locale 0 (min 2 (String.length locale)) in
  match lang with
  | "en" -> Printf.sprintf "%02d/%02d/%04d" month day year
  | "ko" | "ja" | "zh" -> Printf.sprintf "%04d년 %02d월 %02d일" year month day
  | "de" | "ru" -> Printf.sprintf "%02d.%02d.%04d" day month year
  | _ -> Printf.sprintf "%04d-%02d-%02d" year month day  (* ISO default *)
