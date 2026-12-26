type t = {
  version : Head_text.version;
  status : Http.Status.t;
  headers : Http.Header.t;
}

type error =
  | Bad_line_end
  | Bad_status_line
  | Bad_field
  | Too_many_fields
  | Too_long
  | Unsupported_version

let pp_error ppf = function
  | Bad_line_end -> Format.pp_print_string ppf "a line does not end with CR LF"
  | Bad_status_line -> Format.pp_print_string ppf "malformed status line"
  | Bad_field -> Format.pp_print_string ppf "malformed header field"
  | Too_many_fields -> Format.pp_print_string ppf "too many header fields"
  | Too_long -> Format.pp_print_string ppf "the head is too long"
  | Unsupported_version -> Format.pp_print_string ppf "unsupported HTTP version"

let ( let* ) = Result.bind

(* Three digits (RFC 9112 §4). No status is below 100. *)
let is_status_code s =
  String.length s = 3 && s.[0] <> '0' && String.for_all (function '0' .. '9' -> true | _ -> false) s

let status_line line =
  match String.split_on_char ' ' line with
  | version :: code :: _ when is_status_code code && String.for_all Field.is_value_char line ->
    Head_text.version version
    |> Result.map (fun version -> version, Http.Status.of_int (int_of_string code))
    |> Result.map_error (function
         | `Not_a_version -> Bad_status_line
         | `Unsupported -> Unsupported_version)
  | _ -> Error Bad_status_line

let read r =
  let* text =
    Head_text.read r
    |> Result.map_error (function
         | Head_text.Bad_line_end -> Bad_line_end
         | First_line_too_long | Too_long -> Too_long)
  in
  let* version, status = status_line (Head_text.first_line text) in
  let* headers =
    Head_text.fields text
    |> Result.map_error (function
         | `Bad_field -> Bad_field
         | `Too_many_fields -> Too_many_fields)
  in
  Ok { version; status; headers }

type ending =
  | No_body
  | Framed of Framing.t
  | With_connection

let has_no_body ~(meth : Http.Method.t) status =
  meth = `HEAD || status = `No_content || status = `Not_modified || Http.Status.to_int status < 200

let ending ~meth t =
  if has_no_body ~meth t.status then Ok No_body
  else
    Framing.announced ~version:t.version t.headers
    |> Result.map (function
         | Some framing -> Framed framing
         | None -> With_connection)

let keeps_connection t = Head_text.keeps_connection t.version t.headers
