type part = { first : int; length : int }
type choice = Whole | Part of part | Outside

(* A number has as many digits as the client likes. One that is too large for an
   [int] is larger than any length. *)
let number digits =
  if digits <> "" && String.for_all (function '0' .. '9' -> true | _ -> false) digits then
    Some (Option.value (int_of_string_opt digits) ~default:max_int)
  else None

(* [first-last], [first-] or [-suffix]. *)
let resolve ~length range =
  match String.split_on_char '-' range with
  | [ ""; suffix ] -> (
      match number suffix with
      | None -> Whole
      | Some 0 -> Outside
      | Some suffix ->
        let part_length = min suffix length in
        Part { first = length - part_length; length = part_length })
  | [ first; last ] -> (
      match number first, if last = "" then Some max_int else number last with
      | Some first, Some last when first <= last ->
        if first >= length then Outside
        else Part { first; length = min last (length - 1) - first + 1 }
      | Some _, Some _ | None, _ | _, None -> Whole)
  | _ -> Whole

(* The ranges of a value such as [bytes=0-99, 200-]. *)
let ranges value =
  match String.index_opt value '=' with
  | Some i when String.lowercase_ascii (String.trim (String.sub value 0 i)) = "bytes" ->
    String.sub value (i + 1) (String.length value - i - 1)
    |> String.split_on_char ','
    |> List.map String.trim
    |> List.filter (fun range -> range <> "")
  | Some _ | None -> []

let is_same_version etag headers =
  match Http.Header.get_multi headers "if-range", etag with
  | [], _ -> true
  | [ value ], Some current ->
    Option.fold (Etag.parse value) ~none:false ~some:(Etag.equal_weak current)
  | [ _ ], None | _ :: _ :: _, _ -> false

let choose ?etag ~length (meth : Http.Method.t) headers =
  match meth, Http.Header.get_multi headers "range" with
  | (`GET | `HEAD), [ value ] when length > 0 && is_same_version etag headers -> (
      match ranges value with
      | [ range ] -> resolve ~length range
      | [] | _ :: _ :: _ -> Whole)
  | _, _ -> Whole
