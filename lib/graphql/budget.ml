type t = { mutable left : int; refusal : string }

let create limit refusal = { left = limit; refusal }

let spend budget units =
  if units > budget.left then Refusal.refuse Invalid "%s" budget.refusal;
  budget.left <- budget.left - units

let block = 64
let blocks text = String.length text / block
let max_nesting = 64

let check_nesting reason depth =
  if depth > max_nesting then
    Refusal.refuse reason "A value is nested deeper than %d levels" max_nesting

let check_number reason number =
  if not (Float.is_finite number) then
    Refusal.refuse reason "A number is too large for a Float"

let size reason value =
  let rec size ~depth (value : Graphql_parser.value) =
    check_nesting reason depth;
    match value with
    | `Float number ->
      check_number reason number;
      1
    | `Null | `Int _ | `Bool _ -> 1
    | `String text | `Enum text | `Variable text -> 1 + blocks text
    | `List values ->
      List.fold_left (fun sum value -> sum + size ~depth:(depth + 1) value) 1 values
    | `Assoc fields ->
      List.fold_left
        (fun sum (name, value) -> sum + blocks name + size ~depth:(depth + 1) value)
        1 fields
  in
  size ~depth:0 value
