let is_letter = function 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false
let is_digit = function '0' .. '9' -> true | _ -> false

(* RFC 4647 section 2.1: 1*8ALPHA *("-" 1*8alphanum) *)
let is_range text =
  let is_part allowed part =
    part <> "" && String.length part <= 8 && String.for_all allowed part
  in
  match String.split_on_char '-' text with
  | language :: rest ->
    is_part is_letter language
    && List.for_all (is_part (fun c -> is_letter c || is_digit c)) rest
  | [] -> false

(* All languages that have a code have one of two or three letters. *)
let is_locale text =
  let language_length = Option.value (String.index_opt text '-') ~default:(String.length text) in
  is_range text && (language_length = 2 || language_length = 3)

let compare a b = String.compare (String.lowercase_ascii a) (String.lowercase_ascii b)

(* The elements of the header that name a language, in its order. *)
let weighted_ranges header =
  List.filter (fun (range, _) -> is_range range) (Weighted_list.parse header)

let best_first ranges =
  List.stable_sort (fun (_, a) (_, b) -> Int.compare b a) ranges
  |> List.filter_map (fun (range, weight) -> if weight = 0 then None else Some range)

let ranges header = best_first (weighted_ranges header)

(* [general] is [tag] or the beginning of it, up to a hyphen: RFC 4647 section
   3.3.1. Both are in lower case. *)
let covers general tag =
  let length = String.length general in
  String.starts_with ~prefix:general tag
  && (length = String.length tag || tag.[length] = '-')

(* The item with the longest name, the first one if there are several. *)
let longest name items =
  let longer best item =
    match best with
    | Some best when String.length (name best) >= String.length (name item) -> Some best
    | Some _ | None -> Some item
  in
  List.fold_left longer None items

(* {1 Scripts} *)

(* A tag in lower case. [script] is the one that it names, or else the likely one.
   [full] is the name with it: "zh-hant-tw" for "zh-TW". *)
type tag = { name : string; language : string; script : string option; full : string }

let tag_of_string text =
  let name = String.lowercase_ascii text in
  let language, rest =
    match String.split_on_char '-' name with
    | language :: rest -> (language, rest)
    | [] -> (name, [])
  in
  (* What follows a part of one character is an extension, as in "zh-u-co-pinyin". *)
  let rec before_extension = function
    | part :: rest when String.length part > 1 -> part :: before_extension rest
    | _ -> []
  in
  let with_letters count =
    List.find_opt
      (fun part -> String.length part = count && String.for_all is_letter part)
      (before_extension rest)
  in
  match with_letters 4 with
  | Some script -> { name; language; script = Some script; full = name }
  | None -> (
    match Likely_script.find ~language ~region:(with_letters 2) with
    | Some script ->
      { name; language; script = Some script; full = String.concat "-" (language :: script :: rest) }
    | None -> { name; language; script = None; full = name })

module Language_map = Map.Make (String)

(* "zh" alone leaves the script open. If the header also has "zh-TW", the first range of
   that kind tells it. *)
let with_scripts_of_header ranges =
  let is_language_only range = range.name = range.language in
  let add range scripts =
    match range.script with
    | Some script when not (is_language_only range) -> Language_map.add range.language script scripts
    | Some _ | None -> scripts
  in
  let scripts = List.fold_right add ranges Language_map.empty in
  let complete range =
    match Language_map.find_opt range.language scripts with
    | Some script when is_language_only range ->
      { range with script = Some script; full = range.language ^ "-" ^ script }
    | Some _ | None -> range
  in
  List.map complete ranges

(* {1 The locale for a header} *)

let choose ~available ~default header =
  let weighted =
    List.map
      (fun (range, weight) -> (String.lowercase_ascii range, weight))
      (weighted_ranges header)
  in
  let is_refused tag =
    match longest fst (List.filter (fun (range, _) -> covers range tag.name) weighted) with
    | Some (_, weight) -> weight = 0
    | None -> false
  in
  let locales =
    List.filter (fun locale -> not (is_refused locale)) (List.map tag_of_string available)
  in
  let ranges = with_scripts_of_header (List.map tag_of_string (best_first weighted)) in
  (* RFC 4647 section 3.4, with the scripts written out. *)
  let lookup range =
    match List.find_opt (fun locale -> locale.name = range.name) locales with
    | Some locale -> Some locale
    | None ->
      longest
        (fun locale -> locale.full)
        (List.filter (fun locale -> covers locale.full range.full) locales)
  in
  let preferred = function
    | [] -> None
    | candidates ->
      let by_preference = List.filter_map lookup ranges @ (tag_of_string default :: candidates) in
      List.find_opt (fun locale -> List.mem locale candidates) by_preference
  in
  let same_script range =
    let is_same locale = locale.language = range.language && locale.script = range.script in
    if range.script = None then None else preferred (List.filter is_same locales)
  in
  (* From here on, a language with several scripts gets the other one. *)
  let general range =
    longest
      (fun locale -> locale.name)
      (List.filter (fun locale -> covers locale.name range.name) locales)
  in
  let variant range =
    preferred (List.filter (fun locale -> covers range.name locale.name) locales)
  in
  let answer range =
    List.find_map (fun step -> step range) [ lookup; same_script; general; variant ]
  in
  match List.find_map answer ranges with
  | None -> default
  | Some { name; _ } ->
    List.find_opt (fun tag -> String.lowercase_ascii tag = name) available
    |> Option.value ~default
