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

let choose ~available ~default header =
  let lower = String.lowercase_ascii in
  let weighted = List.map (fun (range, weight) -> (lower range, weight)) (weighted_ranges header) in
  let is_refused tag =
    match longest fst (List.filter (fun (range, _) -> covers range tag) weighted) with
    | Some (_, weight) -> weight = 0
    | None -> false
  in
  let acceptable = List.filter (fun tag -> not (is_refused tag)) (List.map lower available) in
  let ranges = best_first weighted in
  let lookup range = longest Fun.id (List.filter (fun tag -> covers tag range) acceptable) in
  let variant range =
    match List.filter (covers range) acceptable with
    | [] -> None
    | variants ->
      let by_preference = List.filter_map lookup ranges @ (lower default :: variants) in
      List.find_opt (fun tag -> List.mem tag variants) by_preference
  in
  let answer range = match lookup range with Some tag -> Some tag | None -> variant range in
  let found = List.find_map answer ranges in
  List.find_opt (fun tag -> Some (lower tag) = found) available |> Option.value ~default
