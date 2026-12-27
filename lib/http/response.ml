type streamed = {
  send : string -> unit;
  await_turn : unit -> unit;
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

let too_late_to_send () = invalid_arg "Response body: send called after the body ended"

type content =
  | Nothing
  | Bytes of string
  | Pieces of { length : int option; write : streamed -> unit }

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

let content ~meth t =
  if is_head meth || not (status_has_content t.status) then Nothing
  else
    match t.body with
    | String s -> Bytes s
    | Stream { length; write } -> Pieces { length; write }
    | Upgrade _ -> Nothing

type framing = No_content | Sized of int | Chunked | Until_close

let framing (version : Head_text.version) content =
  match content, version with
  | Nothing, (`HTTP_1_0 | `HTTP_1_1) -> No_content
  | Bytes s, (`HTTP_1_0 | `HTTP_1_1) -> Sized (String.length s)
  | Pieces { length = Some n; write = _ }, (`HTTP_1_0 | `HTTP_1_1) -> Sized n
  | Pieces { length = None; write = _ }, `HTTP_1_1 -> Chunked
  | Pieces { length = None; write = _ }, `HTTP_1_0 -> Until_close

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

let length_field ~meth t =
  let length =
    match content ~meth t with
    | Bytes s -> Some (string_of_int (String.length s))
    | Pieces { length; write = _ } -> Option.map string_of_int length
    | Nothing when is_head meth && status_has_content t.status -> length_for_head t
    | Nothing -> None
  in
  Option.map (fun length -> content_length, length) length

(* The fields that a handler has set, except those that say where the response ends, and
   what becomes of the connection. [ours] says that. *)
let with_ours t ~date ours =
  let is_ours (name, _) =
    let name = String.lowercase_ascii name in
    name = content_length || name = transfer_encoding || name = connection
  in
  List.filter (fun field -> not (is_ours field)) (Http.Header.to_list t.headers)
  @ ours
  @ if Http.Header.mem t.headers date_field then [] else [ date_field, date ]

let fields ~meth ~date t = with_ours t ~date (Option.to_list (length_field ~meth t))

(* HTTP/1.1 connections stay open unless told otherwise; an HTTP/1.0 client
   that asked for keep-alive has to be told (RFC 9112 §9.3). Other options, such
   as [upgrade], are the handler's. *)
let connection_field ~(version : Head_text.version) ~closes t =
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
  let framing_field =
    match framing with
    | Chunked -> Some (transfer_encoding, "chunked")
    | No_content | Sized _ | Until_close -> length_field ~meth t
  in
  let ours = Option.to_list framing_field @ Option.to_list (connection_field ~version ~closes t) in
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
  List.iter field (with_ours t ~date ours);
  Buffer.add_string head "\r\n";
  Buffer.contents head
