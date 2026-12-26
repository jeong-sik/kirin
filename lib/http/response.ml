type streamed = {
  send : string -> unit;
  stopping : unit Eio.Promise.t;
  timers : Timers.t option;
}

type upgraded = {
  flow : Eio.Flow.two_way_ty Eio.Resource.t;
  stopping : unit Eio.Promise.t;
  input : Input.t;
  output : Output.t;
  timers : Timers.t;
  limits : Limits.t;
}

type body =
  | String of string
  | Stream of { length : int option; write : streamed -> unit }
  | Upgrade of (upgraded -> unit)

type t = { status : Http.Status.t; headers : Http.Header.t; body : body }

type framing = No_content | Sized of int | Chunked | Until_close

(* RFC 9110 §6.4.1: the method of the request and the status decide whether a
   response has content, not the handler. *)
let status_has_content status =
  let code = Http.Status.to_int status in
  code >= 200
  && code <> Http.Status.to_int `No_content
  && code <> Http.Status.to_int `Not_modified

let is_head : Http.Method.t -> bool = function
  | `HEAD -> true
  | `GET | `POST | `PUT | `DELETE | `PATCH | `OPTIONS | `TRACE | `CONNECT | `Other _ -> false

let framing ~meth ~(version : Head.version) t =
  if is_head meth || not (status_has_content t.status) then No_content
  else
    match t.body, version with
    | String s, (`HTTP_1_0 | `HTTP_1_1) -> Sized (String.length s)
    | Stream { length = Some n; write = _ }, (`HTTP_1_0 | `HTTP_1_1) -> Sized n
    | Stream { length = None; write = _ }, `HTTP_1_1 -> Chunked
    | Stream { length = None; write = _ }, `HTTP_1_0 -> Until_close
    | Upgrade _, (`HTTP_1_0 | `HTTP_1_1) -> No_content

let content_length = "content-length"
let transfer_encoding = "transfer-encoding"
let connection = "connection"
let date_field = "date"
let close = "close"
let keep_alive = "keep-alive"

let asks_to_close t = List.mem close (Field.members t.headers connection)

let problem t =
  match List.find_opt (fun field -> not (Field.is_valid field)) (Http.Header.to_list t.headers) with
  | Some (name, _) ->
    Some (Printf.sprintf "the header %S has a character that no header may have" name)
  | None -> (
      match t.body, Http.Status.to_int t.status with
      | Upgrade _, 101 -> None
      | Upgrade _, code -> Some (Printf.sprintf "an upgrade with the status %d instead of 101" code)
      | (String _ | Stream _), 101 -> Some "a 101 that says nothing about what follows"
      | (String _ | Stream _), code when code >= 200 && code <= 999 -> None
      | (String _ | Stream _), code ->
        Some (Printf.sprintf "%d is not the status of a final response" code))

let is_length s = s <> "" && String.for_all (function '0' .. '9' -> true | _ -> false) s

(* The length a HEAD response may announce is the one GET would have sent
   (RFC 9110 §8.6). An empty body says nothing about it: the route may exist
   for HEAD alone and know the length without having the body. Then the
   handler's own value stands, and without one no length is sent. *)
let length_for_head t =
  match t.body with
  | String "" -> (
      match Http.Header.get t.headers content_length with
      | Some s when is_length s -> Some s
      | Some _ | None -> None)
  | String s -> Some (string_of_int (String.length s))
  | Stream { length; write = _ } -> Option.map string_of_int length
  | Upgrade _ -> None

let framing_field ~meth framing t =
  match framing with
  | Sized n -> Some (content_length, string_of_int n)
  | Chunked -> Some (transfer_encoding, "chunked")
  | Until_close -> None
  | No_content ->
    if is_head meth && status_has_content t.status then
      Option.map (fun length -> content_length, length) (length_for_head t)
    else None

(* HTTP/1.1 connections stay open unless told otherwise; an HTTP/1.0 client
   that asked for keep-alive has to be told (RFC 9112 §9.3). Other options, such
   as [upgrade], are the handler's. *)
let connection_field ~(version : Head.version) ~closes t =
  let whether_it_stays =
    match closes, version with
    | true, (`HTTP_1_0 | `HTTP_1_1) -> [ close ]
    | false, `HTTP_1_1 -> []
    | false, `HTTP_1_0 -> [ keep_alive ]
  in
  let others =
    List.filter
      (fun option -> option <> close && option <> keep_alive)
      (Field.members t.headers connection)
  in
  match others @ whether_it_stays with
  | [] -> None
  | options -> Some (connection, String.concat ", " options)

let head ~meth ~version ~closes ~date framing t =
  let is_ours name =
    let name = String.lowercase_ascii name in
    name = content_length || name = transfer_encoding || name = connection
  in
  let head = Buffer.create 256 in
  let field (name, value) =
    Buffer.add_string head name;
    Buffer.add_string head ": ";
    Buffer.add_string head value;
    Buffer.add_string head "\r\n"
  in
  Buffer.add_string head "HTTP/1.1 ";
  Buffer.add_string head (string_of_int (Http.Status.to_int t.status));
  Buffer.add_char head ' ';
  Buffer.add_string head (Option.value (Reason_phrase.of_status t.status) ~default:"");
  Buffer.add_string head "\r\n";
  List.iter
    (fun (name, value) -> if not (is_ours name) then field (name, value))
    (Http.Header.to_list t.headers);
  Option.iter field (framing_field ~meth framing t);
  Option.iter field (connection_field ~version ~closes t);
  if not (Http.Header.mem t.headers date_field) then field (date_field, date);
  Buffer.add_string head "\r\n";
  Buffer.contents head
