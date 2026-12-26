type t = {
  trace_id : string;
  span_id : string;
  is_sampled : bool;
  is_random : bool;
  state : string list;
}

let parent_field = "traceparent"
let state_field = "tracestate"

(* -- traceparent ------------------------------------------------------------ *)

let sampled = 0b01
let random = 0b10

let is_hex length text =
  let is_digit = function '0' .. '9' | 'a' .. 'f' -> true | _ -> false in
  String.length text = length && String.for_all is_digit text

let is_id length text = is_hex length text && String.exists (fun c -> c <> '0') text

(* "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01". A later version than 00 has
   the same parts, and can have more after them. *)
let parse_parent text =
  match String.split_on_char '-' text with
  | version :: trace_id :: span_id :: flags :: later
    when is_hex 2 version && version <> "ff" && is_id 32 trace_id && is_id 16 span_id
         && is_hex 2 flags
         && (later = [] || version <> "00") ->
    Some (trace_id, span_id, int_of_string ("0x" ^ flags))
  | _ -> None

(* -- tracestate ------------------------------------------------------------- *)

let most_members = 32
let longest_part = 256

let is_key text =
  let is_first = function 'a' .. 'z' | '0' .. '9' -> true | _ -> false in
  let is_next c = is_first c || String.contains "_-*/@" c in
  text <> "" && String.length text <= longest_part && is_first text.[0] && String.for_all is_next text

let is_value text =
  let is_allowed c = ' ' <= c && c <= '~' && c <> '=' in
  text <> "" && String.length text <= longest_part && String.for_all is_allowed text

let is_member text =
  match String.index_opt text '=' with
  | None -> false
  | Some i ->
    is_key (String.sub text 0 i) && is_value (String.sub text (i + 1) (String.length text - i - 1))

(* A client can send much more than a trace needs. *)
let most_bytes = 512
let is_long member = String.length member > 128

(* Leaves out members that [may_go], the last ones first, as long as there is too much. *)
let shorten ~may_go members =
  let leave_out member (kept, too_much) =
    if too_much > 0 && may_go member then (kept, too_much - String.length member - 1)
    else (member :: kept, too_much)
  in
  let too_much = String.length (String.concat "," members) - most_bytes in
  List.rev (fst (List.fold_right leave_out (List.rev members) ([], too_much)))

(* A field on several lines is one list. It can have empty members. *)
let parse_state lines =
  let members =
    List.concat_map (String.split_on_char ',') lines
    |> List.map String.trim
    |> List.filter (fun member -> member <> "")
  in
  if List.compare_length_with members most_members <= 0 && List.for_all is_member members then
    members |> shorten ~may_go:is_long |> shorten ~may_go:(fun _ -> true)
  else []

(* -- Both ------------------------------------------------------------------- *)

let of_headers headers =
  match List.map parse_parent (Http.Header.get_multi headers parent_field) with
  | [ Some (trace_id, span_id, flags) ] ->
    Some
      {
        trace_id;
        span_id;
        is_sampled = flags land sampled <> 0;
        is_random = flags land random <> 0;
        state = parse_state (Http.Header.get_multi headers state_field);
      }
  | _ -> None

let to_headers { trace_id; span_id; is_sampled; is_random; state } =
  let flags = (if is_sampled then sampled else 0) lor if is_random then random else 0 in
  let parent = (parent_field, Printf.sprintf "00-%s-%s-%02x" trace_id span_id flags) in
  if state = [] then [ parent ] else [ parent; (state_field, String.concat "," state) ]
