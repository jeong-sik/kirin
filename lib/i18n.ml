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

type message =
  | Plain of string
  | Plural of {
      locale : locale;  (* of the text, not of the request *)
      zero : string option;
      one : string;
      few : string option;
      many : string option;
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
  let add all (key, message) = Key_map.add key message all in
  update locale
    (fun entry -> { entry with messages = List.fold_left add entry.messages messages })
    t

let add_translations locale pairs t =
  check_locale "add_translations" locale;
  add_messages locale (List.map (fun (key, text) -> (key, Plain text)) pairs) t

let add_plural locale ~key ~one ~other ?zero ?few ?many t =
  check_locale "add_plural" locale;
  add_messages locale [ (key, Plural { locale; zero; one; few; many; other }) ] t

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

(** {1 Plural Rules} *)

(** Plural category *)
type plural_category = Zero | One | Few | Many | Other

(** Get plural category for a count in a given locale *)
let plural_category locale count =
  (* Simplified CLDR plural rules *)
  let lang = String.sub locale 0 (min 2 (String.length locale)) in
  match lang with
  | "en" | "de" | "es" | "it" | "pt" | "nl" ->
    if count = 1 then One else Other
  | "fr" ->
    if count = 0 || count = 1 then One else Other
  | "ko" | "ja" | "zh" | "vi" | "th" ->
    Other  (* No plural distinction *)
  | "ru" | "uk" ->
    (* East Slavic: 1,21,31.. -> One; 2-4,22-24.. -> Few; rest -> Many *)
    let mod10 = count mod 10 in
    let mod100 = count mod 100 in
    if mod10 = 1 && mod100 <> 11 then One
    else if mod10 >= 2 && mod10 <= 4 && (mod100 < 12 || mod100 > 14) then Few
    else Many
  | "pl" | "cs" | "sk" ->
    (* West Slavic: exactly 1 -> One; 2-4,22-24.. -> Few; rest -> Other *)
    let mod10 = count mod 10 in
    let mod100 = count mod 100 in
    if count = 1 then One
    else if mod10 >= 2 && mod10 <= 4 && (mod100 < 12 || mod100 > 14) then Few
    else Other
  | "ar" ->
    if count = 0 then Zero
    else if count = 1 then One
    else if count = 2 then Few  (* Arabic dual *)
    else if count mod 100 >= 3 && count mod 100 <= 10 then Few
    else if count mod 100 >= 11 then Many
    else Other
  | _ ->
    if count = 1 then One else Other

(** {1 Loading from Files} *)

(** Load translations from JSON file *)
let load_json ~locale ~path t =
  let content = Fs_compat.load path in
  let json = Yojson.Safe.from_string content in
  let pairs = match json with
    | `Assoc pairs ->
      List.filter_map (fun (k, v) ->
        match v with
        | `String s -> Some (k, s)
        | _ -> None  (* Skip non-string values for now *)
      ) pairs
    | _ -> []
  in
  add_translations locale pairs t

(** Load from directory (one JSON file per locale) *)
let load_directory ~path t =
  let files = Sys.readdir path in
  Array.fold_left (fun t filename ->
    if Filename.check_suffix filename ".json" then
      let locale = Filename.chop_suffix filename ".json" in
      load_json ~locale ~path:(Filename.concat path filename) t
    else t
  ) t files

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
      | Plural { locale; zero; one; few; many; other }, Some count -> (
        match plural_category locale count with
        | Zero -> Option.value zero ~default:other
        | One -> one
        | Few -> Option.value few ~default:other
        | Many -> Option.value many ~default:other
        | Other -> other)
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
