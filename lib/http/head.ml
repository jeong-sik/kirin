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

let max_fields = Head_text.max_fields

let ( let* ) = Result.bind

let line_end = "\r\n"
let line_end_length = String.length line_end

let skip_empty_line r =
  Input.ensure r line_end_length;
  if Cstruct.to_string ~len:line_end_length (Input.peek r) = line_end then
    Input.consume r line_end_length

let version s =
  Head_text.version s
  |> Result.map_error (function
       | `Not_a_version -> Bad_request_line
       | `Unsupported -> Unsupported_version)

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

let fields text =
  Head_text.fields text
  |> Result.map_error (function
       | `Bad_field -> Bad_field
       | `Too_many_fields -> Too_many_fields)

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

let parse text =
  let* meth, target_authority, target, version = request_line (Head_text.first_line text) in
  let* headers = fields text in
  let headers = without_ignored_upgrade version headers in
  let* host_authority = host_field version headers in
  match target_authority with
  | None -> Ok { meth; target; authority = host_authority; version; headers }
  | Some authority ->
    let headers = Http.Header.replace headers host authority in
    Ok { meth; target; authority = Some authority; version; headers }

let read_text r =
  Head_text.read r
  |> Result.map_error (function
       | Head_text.Bad_line_end -> Bad_line_end
       | First_line_too_long -> Target_too_long
       | Too_long -> Fields_too_long)

let read r =
  skip_empty_line r;
  let* text = read_text r in
  parse text

let wants_connection_kept t = Head_text.keeps_connection t.version t.headers

let expects_continue t =
  match t.version with
  | `HTTP_1_1 -> List.mem "100-continue" (Field.members t.headers "expect")
  | `HTTP_1_0 -> false
