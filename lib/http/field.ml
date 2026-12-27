let is_token_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9'
  | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '.' | '^' | '_' | '`' | '|' | '~' ->
    true
  | _ -> false

let is_token s = s <> "" && String.for_all is_token_char s

let is_value_char c = (c >= ' ' && c <> '\x7f') || c = '\t'
let is_valid (name, value) = is_token name && String.for_all is_value_char value

let for_all_between p s start stop =
  let rec go i = i = stop || (p s.[i] && go (i + 1)) in
  go start

let is_blank = function ' ' | '\t' -> true | _ -> false

let parse s ~start ~stop =
  match String.index_from_opt s start ':' with
  | Some colon
    when colon > start && colon < stop
         && for_all_between is_token_char s start colon
         && for_all_between is_value_char s (colon + 1) stop ->
    let rec first i = if i < stop && is_blank s.[i] then first (i + 1) else i in
    let from = first (colon + 1) in
    let rec last i = if i > from && is_blank s.[i - 1] then last (i - 1) else i in
    Some (String.sub s start (colon - start), String.sub s from (last stop - from))
  | Some _ | None -> None

let members headers name =
  Http.Header.get_multi headers name
  |> List.concat_map (String.split_on_char ',')
  |> List.filter_map (fun member ->
       match String.trim member with
       | "" -> None
       | member -> Some (String.lowercase_ascii member))
