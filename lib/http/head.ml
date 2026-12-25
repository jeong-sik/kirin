type version = [ `HTTP_1_0 | `HTTP_1_1 ]

type target = Resource of Target.t | Whole_server

type t = {
  meth : Http.Method.t;
  target : target;
  authority : string option;
  version : version;
  headers : Http.Header.t;
}

type error =
  | Bad_line_end
  | Bad_request_line
  | Bad_target of Target.error
  | Bad_field
  | Bad_host
  | Too_many_fields
  | Target_too_long
  | Fields_too_long
  | Unsupported_method
  | Unsupported_version

let pp_error ppf = function
  | Bad_line_end -> Format.pp_print_string ppf "a line does not end with CR LF"
  | Bad_request_line -> Format.pp_print_string ppf "malformed request line"
  | Bad_target e -> Target.pp_error ppf e
  | Bad_field -> Format.pp_print_string ppf "malformed header field"
  | Bad_host -> Format.pp_print_string ppf "missing, repeated or malformed Host"
  | Too_many_fields -> Format.pp_print_string ppf "too many header fields"
  | Target_too_long -> Format.pp_print_string ppf "the request line is too long"
  | Fields_too_long -> Format.pp_print_string ppf "the header fields are too long"
  | Unsupported_method -> Format.pp_print_string ppf "CONNECT is not supported"
  | Unsupported_version -> Format.pp_print_string ppf "unsupported HTTP version"

let error_status : error -> Http.Status.t = function
  | Bad_line_end | Bad_request_line | Bad_target _ | Bad_field | Bad_host -> `Bad_request
  | Target_too_long -> `Request_uri_too_long
  | Too_many_fields | Fields_too_long -> `Request_header_fields_too_large
  | Unsupported_method -> `Not_implemented
  | Unsupported_version -> `Http_version_not_supported

let max_fields = 100

let ( let* ) = Result.bind

let line_end = "\r\n"
let line_end_length = String.length line_end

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

let rec head_length r ~line_start ~from =
  let data = Input.peek r in
  match search data ~line_start ~from with
  | Found length -> Ok length
  | Bad_line -> Error Bad_line_end
  | Need_more { line_start } -> (
      let received = Cstruct.length data in
      match Input.ensure r (received + 1) with
      | () -> head_length r ~line_start ~from:received
      | exception Input.Full ->
        Error (if line_start = 0 then Target_too_long else Fields_too_long))

let skip_empty_line r =
  Input.ensure r line_end_length;
  if Cstruct.to_string ~len:line_end_length (Input.peek r) = line_end then
    Input.consume r line_end_length

(* Reading the fields of a head whose lines all end with CR LF and whose last
   line is empty, which [head_length] has made sure of. [stop] is the position
   of the CR. *)

let line_stop s start = String.index_from s start '\n' - 1

let version s : (version, error) result =
  let is_digit = function '0' .. '9' -> true | _ -> false in
  match s with
  | "HTTP/1.1" -> Ok `HTTP_1_1
  | "HTTP/1.0" -> Ok `HTTP_1_0
  | _ when String.length s = 8 && String.starts_with ~prefix:"HTTP/" s
           && is_digit s.[5] && s.[6] = '.' && is_digit s.[7] ->
    if s.[5] = '1' then Ok `HTTP_1_1 else Error Unsupported_version
  | _ -> Error Bad_request_line

let request_target meth raw =
  match (meth : Http.Method.t), raw with
  | `CONNECT, _ -> Error Unsupported_method
  | `OPTIONS, "*" -> Ok (None, Whole_server)
  | _ ->
    Target.parse raw
    |> Result.map (fun (authority, target) -> authority, Resource target)
    |> Result.map_error (fun e -> Bad_target e)

let request_line line =
  match String.split_on_char ' ' line with
  | [ meth; target; version_ ] when Field.is_token meth ->
    let* version = version version_ in
    let meth = Http.Method.of_string meth in
    let* authority, target = request_target meth target in
    Ok (meth, authority, target, version)
  | _ -> Error Bad_request_line

(* The fields are collected in reverse, the order [Http.Header.t] keeps them in. *)
let rec fields s start count acc =
  let stop = line_stop s start in
  if stop = start then Ok (Http.Header.of_list_rev acc)
  else if count = max_fields then Error Too_many_fields
  else
    match Field.parse s ~start ~stop with
    | Some field -> fields s (stop + line_end_length) (count + 1) (field :: acc)
    | None -> Error Bad_field

let host = "host"

(* RFC 9112 §3.2: exactly one Host, which may be empty. HTTP/1.0 had none. *)
let host_field (version : version) headers =
  match version, Http.Header.get_multi headers host with
  | `HTTP_1_0, [] | (`HTTP_1_0 | `HTTP_1_1), [ "" ] -> Ok None
  | (`HTTP_1_0 | `HTTP_1_1), [ h ] when Target.is_authority h -> Ok (Some h)
  | (`HTTP_1_0 | `HTTP_1_1), _ -> Error Bad_host

(* RFC 9110 §7.8: in an HTTP/1.0 request the field has to be ignored. *)
let without_ignored_upgrade (version : version) headers =
  match version with
  | `HTTP_1_0 -> Http.Header.remove headers "upgrade"
  | `HTTP_1_1 -> headers

let parse s =
  let stop = line_stop s 0 in
  let* meth, target_authority, target, version = request_line (String.sub s 0 stop) in
  let* headers = fields s (stop + line_end_length) 0 [] in
  let headers = without_ignored_upgrade version headers in
  let* host_authority = host_field version headers in
  match target_authority with
  | None -> Ok { meth; target; authority = host_authority; version; headers }
  | Some authority ->
    let headers = Http.Header.replace headers host authority in
    Ok { meth; target; authority = Some authority; version; headers }

let read r =
  skip_empty_line r;
  let* length = head_length r ~line_start:0 ~from:0 in
  let head = Cstruct.to_string ~len:length (Input.peek r) in
  Input.consume r length;
  parse head

let wants_connection_kept t =
  let options = Field.members t.headers "connection" in
  let has option = List.mem option options in
  (not (has "close"))
  && match t.version with `HTTP_1_1 -> true | `HTTP_1_0 -> has "keep-alive"

let expects_continue t =
  match t.version with
  | `HTTP_1_1 -> List.mem "100-continue" (Field.members t.headers "expect")
  | `HTTP_1_0 -> false
