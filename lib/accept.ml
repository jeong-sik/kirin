type range = { name : string; weight : int; position : int }
type t = range list

let anything = "*/*"

let parse value =
  let ranges =
    match Weighted_list.parse value with
    | [] -> [ (anything, 1000) ]
    | ranges -> ranges
  in
  List.mapi
    (fun position (range, weight) -> { name = Header_value.main range; weight; position })
    ranges

(* The range that decides about a media type, and how far it is from naming it: 0 for the type
   itself, 1 for [text/*] and 2 for [*/*]. *)
let deciding media_type accept =
  let group = List.hd (String.split_on_char '/' media_type) ^ "/*" in
  List.find_mapi
    (fun distance name ->
      List.find_opt (fun range -> String.equal range.name name) accept
      |> Option.map (fun range -> (range, distance)))
    [ media_type; group; anything ]

let weight media_type accept =
  match deciding media_type accept with
  | Some (range, _) -> range.weight
  | None -> 0

(* The sort is stable, so of equal ones the first of [media_types] stays the first. *)
let preferred media_types accept =
  let rank media_type =
    match deciding media_type accept with
    | Some ({ weight; position; _ }, distance) when weight > 0 ->
      Some ((-weight, distance, position), media_type)
    | Some _ | None -> None
  in
  let ranked = List.filter_map rank media_types in
  match List.stable_sort (fun (one, _) (other, _) -> compare one other) ranked with
  | [] -> None
  | (_, best) :: _ -> Some best
