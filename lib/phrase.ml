type part =
  | Plain of string
  | Placeholder of { name : string; written : string }

type t = part list

let is_double brace text i = i + 1 < String.length text && text.[i] = brace && text.[i + 1] = brace

(* The parts of any text. A "{{" that opens no placeholder is plain text. *)
let read text =
  let length = String.length text in
  let rec first_brace i =
    if i < length && text.[i] <> '{' && text.[i] <> '}' then first_brace (i + 1) else i
  in
  let with_plain from until parts =
    if until > from then Plain (String.sub text from (until - from)) :: parts else parts
  in
  (* [parts] is in reverse. The plain text that [i] is in starts at [from]. *)
  let rec read_from from i parts =
    if i >= length then List.rev (with_plain from length parts)
    else if not (is_double '{' text i) then read_from from (i + 1) parts
    else
      let close = first_brace (i + 2) in
      if not (is_double '}' text close) then read_from from (i + 1) parts
      else
        let next = close + 2 in
        let name = String.trim (String.sub text (i + 2) (close - i - 2)) in
        let written = String.sub text i (next - i) in
        read_from next next (Placeholder { name; written } :: with_plain from i parts)
  in
  read_from 0 0 []

type mistake = Unclosed_placeholder | Invisible_character of Uchar.t

let mistake_in = function
  | Placeholder { written; name = _ } ->
    Option.map (fun c -> Invisible_character c) (Invisible_space.find written)
  | Plain text ->
    if Seq.exists (is_double '{' text) (Seq.init (String.length text) Fun.id) then
      Some Unclosed_placeholder
    else None

let parse text =
  let parts = read text in
  match List.find_map mistake_in parts with
  | Some mistake -> Error mistake
  | None -> Ok parts

let fill t args =
  let out = Buffer.create 64 in
  List.iter
    (function
      | Plain text -> Buffer.add_string out text
      | Placeholder { name; written } ->
        Buffer.add_string out (Option.value (List.assoc_opt name args) ~default:written))
    t;
  Buffer.contents out

let interpolate text args = fill (read text) args
