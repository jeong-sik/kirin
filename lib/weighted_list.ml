let max_weight = 1000

(* The weight of [s] if it is qvalue syntax:
   ( "0" [ "." 0*3DIGIT ] ) / ( "1" [ "." 0*3("0") ] ). Anything else (inf,
   1_0, 0x1, nan, 1.5, a sign, a space) is [None]. *)
let parse_qvalue s =
  let len = String.length s in
  let is_digit c = c >= '0' && c <= '9' in
  if len = 0 || len > String.length "0.000" then None
  else
    let decimals =
      if len = 1 then Some ""
      else if s.[1] = '.' then Some (String.sub s 2 (len - 2))
      else None
    in
    match s.[0], decimals with
    | '0', Some d when String.for_all is_digit d ->
      (* Right-pad to three digits: "0.5" is 500 thousandths. *)
      Some (int_of_string (d ^ String.make (3 - String.length d) '0'))
    | '1', Some d when String.for_all (fun c -> c = '0') d -> Some max_weight
    | _, (Some _ | None) -> None

(* RFC 9110, 12.5.1: a parameter named q is the weight, wherever it stands. *)
let weight_or_other parameter =
  match String.split_on_char '=' parameter with
  | name :: value when String.lowercase_ascii (String.trim name) = "q" ->
    Either.Left (parse_qvalue (String.concat "=" value))
  | _ :: _ | [] -> Either.Right parameter

let parse_element raw =
  match List.map String.trim (String.split_on_char ';' raw) with
  | [] | "" :: _ -> None
  | name :: parameters -> (
      let weights, others = List.partition_map weight_or_other parameters in
      let item = String.concat ";" (name :: others) in
      match weights with
      | [] -> Some (item, max_weight)
      | [ weight ] -> Option.map (fun weight -> (item, weight)) weight
      | _ :: _ :: _ -> None)

let parse value = List.filter_map parse_element (String.split_on_char ',' value)
