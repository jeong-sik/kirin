(** Response module - HTTP response construction *)

type streamed = Kirin_http.Response.streamed = {
  send : string -> unit;
  await_turn : unit -> unit;
  stopping : unit Eio.Promise.t;
  timers : Kirin_http.Timers.t option;
}

type upgraded = Kirin_http.Response.upgraded = {
  flow : Eio.Flow.two_way_ty Eio.Resource.t;
  stopping : unit Eio.Promise.t;
  input : Kirin_http.Input.t;
  output : Kirin_http.Output.t;
  timers : Kirin_http.Timers.t;
  limits : Kirin_http.Limits.t;
}

type body =
  | String of string
  | Stream of { length : int option; write : streamed -> unit }
  | Upgrade of (upgraded -> unit)
  | Problem of Problem.t

(** Response type *)
type t = {
  status : Http.Status.t;
  headers : Http.Header.t;
  body : body;
}

(* The server answers 500 instead of sending such a header. Raising here names
   the code that made it. *)
let check_header ~fn name value =
  if not (Kirin_http.Field.is_valid (name, value)) then
    invalid_arg
      (Printf.sprintf "Response.%s: the header %S has a character that no header may have" fn name)

(* The first status that says that something went wrong. *)
let first_error = 400

let check_error ~fn status =
  let code = Http.Status.to_int status in
  if code < first_error then
    invalid_arg (Printf.sprintf "Response.%s: a problem with the status %d, which is no error" fn code)

(** Create a basic response *)
let make ?(status = `OK) ?(headers = []) body =
  List.iter (fun (name, value) -> check_header ~fn:"make" name value) headers;
  let body = match body with
    | `String s -> String s
    | `Stream write -> Stream { length = None; write = (fun { send; _ } -> write send) }
    | `Problem problem ->
      check_error ~fn:"make" status;
      Problem problem
  in
  { status; headers = Http.Header.of_list headers; body }

(** Get status code *)
let status t = t.status

(** Get headers *)
let headers t = t.headers

(** Get body *)
let body t = t.body

(** The whole body as one string; runs the writer of a streamed body *)
let body_to_string t =
  match t.body with
  | String s -> s
  | Upgrade _ -> ""
  | Problem problem -> Yojson.Safe.to_string (Problem.to_json ~status:t.status problem)
  | Stream { write; length = _ } ->
    let buf = Buffer.create 1024 in
    write
      {
        send = Buffer.add_string buf;
        await_turn = ignore;
        stopping = fst (Eio.Promise.create ());
        timers = None;
      };
    Buffer.contents buf

(** Get a specific header by name *)
let header name t = Http.Header.get t.headers name

(** Get status as int *)
let status_code t = Http.Status.to_int t.status

let set_header name value t =
  check_header ~fn:"set_header" name value;
  { t with headers = Http.Header.replace t.headers name value }

let add_header name value t =
  check_header ~fn:"add_header" name value;
  { t with headers = Http.Header.add t.headers name value }

(** Set status code *)
let with_status status t =
  (match t.body with
   | Problem _ -> check_error ~fn:"with_status" status
   | String _ | Stream _ | Upgrade _ -> ());
  { t with status }

(** ---- Response Helpers ---- *)

let data ?status ~content_type bytes =
  make ?status ~headers:[ ("content-type", content_type) ] (`String bytes)

(** Plain text response *)
let text ?status body = data ?status ~content_type:"text/plain; charset=utf-8" body

(** HTML response *)
let html ?status ?(doctype = false) body =
  let body = if doctype then "<!DOCTYPE html>\n" ^ body else body in
  data ?status ~content_type:"text/html; charset=utf-8" body

(** JSON from string (already serialized) *)
let json_string ?status body = data ?status ~content_type:"application/json; charset=utf-8" body

(** JSON response *)
let json ?status body = json_string ?status (Yojson.Safe.to_string body)

(** Empty response with just status *)
let empty status =
  make ~status (`String "")

type redirection =
  [ `See_other
  | `Temporary_redirect
  | `Permanent_redirect
  | `Found
  | `Moved_permanently ]

let redirection_of_int = function
  | 301 -> Some `Moved_permanently
  | 302 -> Some `Found
  | 303 -> Some `See_other
  | 307 -> Some `Temporary_redirect
  | 308 -> Some `Permanent_redirect
  | _ -> None

(* RFC 3986 section 2: unreserved, reserved, and the sign of what is encoded already. *)
let is_for_addresses = function
  | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | '~' -> true
  | ':' | '/' | '?' | '#' | '[' | ']' | '@' -> true
  | '!' | '$' | '&' | '\'' | '(' | ')' | '*' | '+' | ',' | ';' | '=' -> true
  | '%' -> true
  | _ -> false

let with_escapes address =
  let written = Buffer.create (String.length address) in
  String.iter
    (fun c ->
      if is_for_addresses c then Buffer.add_char written c
      else Printf.bprintf written "%%%02X" (Char.code c))
    address;
  Buffer.contents written

let redirect ?(status : redirection = `See_other) address =
  (* A line break is nobody's address. It is an error, as in any other header. *)
  check_header ~fn:"redirect" "location" address;
  make ~status:(status :> Http.Status.t) ~headers:[ ("location", with_escapes address) ] (`String "")

(* Browsers read a backslash as a slash, and drop tabs and line breaks before they
   look at an address. https://url.spec.whatwg.org/#concept-basic-url-parser *)
let is_local target =
  String.starts_with ~prefix:"/" target
  && (not (String.starts_with ~prefix:"//" target))
  && String.for_all (function '\\' | '\000' .. '\031' | '\127' -> false | _ -> true) target

let redirect_local ?status ~default target =
  redirect ?status
    (match target with
     | Some target when is_local target -> target
     | Some _ | None -> default)

let problem ?kind ?title ?detail ?members status =
  check_error ~fn:"problem" status;
  {
    status;
    (* Nobody shall keep it: what is missing now may be there in a minute. *)
    headers = Http.Header.of_list [ ("cache-control", "no-store") ];
    body = Problem (Problem.make ?kind ?title ?detail ?members ());
  }

let not_found ?detail () = problem ?detail `Not_found
let bad_request ?detail () = problem ?detail `Bad_request
let server_error ?detail () = problem ?detail `Internal_server_error

(** Stream response *)
let stream ?(status = `OK) ?(headers = []) ?length write =
  (match length with
   | Some n when n < 0 -> invalid_arg (Printf.sprintf "Response.stream: negative length %d" n)
   | Some _ | None -> ());
  { (make ~status ~headers (`String "")) with
    body = Stream { length; write = (fun { send; _ } -> write send) } }

(* An Eio sink over the [send] of a streamed body. *)
module Body_sink = struct
  type t = string -> unit

  (* A buffer can be as long as a file. So each call takes one slice of it, and whoever writes
     calls again for the rest. *)
  let single_write send buffers =
    match Cstruct.shiftv buffers 0 with
    | [] -> send ""; 0
    | buffer :: _ ->
      let length = min (Cstruct.length buffer) Kirin_http.Output.slice_size in
      send (Cstruct.to_string ~len:length buffer);
      length

  let copy send ~src = Eio.Flow.Pi.simple_copy ~single_write send ~src
end

let body_sink =
  let operations = Eio.Flow.Pi.sink (module Body_sink) in
  fun send -> Eio.Resource.T (send, operations)

let stream_flow ?status ?headers ?length write =
  stream ?status ?headers ?length (fun send -> write (body_sink send))

let attachment name t =
  if Http.Status.to_int t.status >= 400 then t
  else
    let headers =
      Http.Header.replace t.headers "content-disposition" (Content_disposition.attachment name)
    in
    { t with headers }

(** The answer to a request for another protocol *)
let upgrade ~protocol ?(headers = []) run =
  let headers = ("upgrade", protocol) :: ("connection", "upgrade") :: headers in
  { (make ~status:`Switching_protocols ~headers (`String "")) with body = Upgrade run }

let to_http ?(accept = "") t : Kirin_http.Response.t =
  let { status; headers; body } = t in
  match body with
  | String s -> { status; headers; body = String s }
  | Stream { length; write } -> { status; headers; body = Stream { length; write } }
  | Upgrade run -> { status; headers; body = Upgrade run }
  | Problem problem ->
    let content_type, text =
      if Problem.prefers_html accept then
        ("text/html; charset=utf-8", Problem.to_html ~status problem)
      else (Problem.json_type, Yojson.Safe.to_string (Problem.to_json ~status problem))
    in
    let headers =
      Http.Header.add (Http.Header.replace headers "content-type" content_type) "vary" "accept"
    in
    { status; headers; body = String text }

(** HTMX-specific response with swap headers *)
let htmx ?(status = `OK) ?target ?swap body =
  let resp = html ~status body in
  let resp = match target with
    | Some t -> set_header "HX-Retarget" t resp
    | None -> resp
  in
  match swap with
  | Some s -> set_header "HX-Reswap" s resp
  | None -> resp
