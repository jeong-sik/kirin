type version = [ `HTTP_1_0 | `HTTP_1_1 ]

type error =
  | Bad_line_end
  | First_line_too_long
  | Too_long

let line_end_length = String.length "\r\n"

(* Finding the end of the head in what has arrived so far. *)

type search =
  | Found of int  (* the length of the head, its empty line included *)
  | Bad_line
  | Need_more of { line_start : int }  (* where the line begins that is not complete *)

(* [search data ~line_start ~from] looks at the lines of [data] from
   [line_start] on. There is no line feed between [line_start] and [from]. *)
let rec search (data : Cstruct.t) ~line_start ~from =
  match Bigstringaf.memchr data.buffer (data.off + from) '\n' (data.len - from) with
  | -1 -> Need_more { line_start }
  | at ->
    let line_feed = at - data.off in
    if line_feed = line_start || Cstruct.get_char data (line_feed - 1) <> '\r' then Bad_line
    else
      let next = line_feed + 1 in
      if line_feed - 1 = line_start then Found next else search data ~line_start:next ~from:next

let rec length r ~line_start ~from =
  let data = Input.peek r in
  match search data ~line_start ~from with
  | Found length -> Ok length
  | Bad_line -> Error Bad_line_end
  | Need_more { line_start } -> (
      let received = Cstruct.length data in
      match Input.ensure r (received + 1) with
      | () -> length r ~line_start ~from:received
      | exception Input.Full -> Error (if line_start = 0 then First_line_too_long else Too_long))

let read r =
  length r ~line_start:0 ~from:0
  |> Result.map (fun length ->
       let text = Cstruct.to_string ~len:length (Input.peek r) in
       Input.consume r length;
       text)

(* All lines of a text that [read] has returned end with CR LF, and the last one is
   empty. This is the position of the CR. *)
let line_stop text start = String.index_from text start '\n' - 1

let first_line text = String.sub text 0 (line_stop text 0)

let max_fields = 100

let fields text =
  (* They are collected in reverse, the order [Http.Header.t] keeps them in. *)
  let rec go start count acc =
    let stop = line_stop text start in
    if stop = start then Ok (Http.Header.of_list_rev acc)
    else if count = max_fields then Error `Too_many_fields
    else
      match Field.parse text ~start ~stop with
      | Some field -> go (stop + line_end_length) (count + 1) (field :: acc)
      | None -> Error `Bad_field
  in
  go (line_stop text 0 + line_end_length) 0 []

let version s =
  let is_digit = function '0' .. '9' -> true | _ -> false in
  match s with
  | "HTTP/1.1" -> Ok `HTTP_1_1
  | "HTTP/1.0" -> Ok `HTTP_1_0
  | _ when String.length s = 8 && String.starts_with ~prefix:"HTTP/" s
           && is_digit s.[5] && s.[6] = '.' && is_digit s.[7] ->
    if s.[5] = '1' then Ok `HTTP_1_1 else Error `Unsupported
  | _ -> Error `Not_a_version

let keeps_connection (version : version) headers =
  let options = Field.members headers "connection" in
  let has option = List.mem option options in
  (not (has "close"))
  && match version with `HTTP_1_1 -> true | `HTTP_1_0 -> has "keep-alive"
