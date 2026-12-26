module Request = Kirin.Request
module Response = Kirin.Response
module Timers = Kirin_http.Timers

(* Who can take a call back with a message: the one who has started it, in the same
   session. The [id] of the caller, and the name of the session. *)
type client = string * string

type 'p t = {
  server : 'p Server.t;
  access : 'p Access.t;
  on_finished : 'p Watch.finished -> unit;
  calls : client Calls.t;
}

(* Long enough for nearly every call, and short enough for the proxies on the
   way, which close a connection that is quiet. *)
let seconds_before_a_stream = 15.

let version_header = "mcp-protocol-version"
let session_header = "mcp-session-id"

let respond id reply = Response.json (Jsonrpc.response id reply)
let refuse status id error = Response.json ~status (Jsonrpc.failure id error)
let invalid why = Jsonrpc.error Invalid_request why
let accepted () = Response.empty `Accepted

(* Work that runs functions of the application. The answer is JSON when the
   result is there soon. If not, or if there is progress to report, it is an
   event stream. When the client leaves, the work is cancelled with the
   request. *)
let run req id params work =
  Request.set_time_limit infinity req;
  let running = Running.start ~fork:(fun fn -> Request.fork fn req) id params work in
  let stream first =
    Kirin.Sse.stream (fun send ->
      let send json = send (Kirin.Sse.data (Yojson.Safe.to_string json)) in
      Running.pass_on running send (first ()))
  in
  let soon =
    match Request.timers req with
    | None -> Ok (Running.next running)
    | Some timers -> Timers.within timers seconds_before_a_stream (fun _ -> Running.next running)
  in
  match soon with
  | Ok (Last json) -> Response.json json
  | Ok ((Progress _ | Cancelled) as message) -> stream (fun () -> message)
  | Error `Timeout -> stream (fun () -> Running.next running)

(* 2026-07-28 *)

let ( let* ) = Result.bind

(* Names that a header cannot carry come as "=?base64?...?=". *)
let decoded text =
  let prefix = "=?base64?" and suffix = "?=" in
  let start = String.length prefix in
  let length = String.length text - start - String.length suffix in
  if length >= 0 && String.starts_with ~prefix text && String.ends_with ~suffix text then
    Result.value (Base64.decode (String.sub text start length)) ~default:text
  else text

let mismatch name why = Error (Jsonrpc.error Header_mismatch (Printf.sprintf "The header %s %s" name why))

(* A proxy may decide by the headers what it lets through. So they have to say
   the same as the body. *)
let check_header ?(read = Fun.id) req name expected =
  match Http.Header.get_multi (Request.headers req) name with
  | [ value ] when String.equal (read (String.trim value)) expected -> Ok ()
  | [ _ ] -> mismatch name "does not say the same as the body"
  | [] -> mismatch name "is missing"
  | _ :: _ :: _ -> mismatch name "is there more than once"

let check_modern req watch meth params =
  let* version = Revision.named params in
  let* () = check_header req version_header version in
  let* () = Revision.check version params in
  let* () = check_header req "mcp-method" meth in
  match Watch.asked watch with
  | Some name -> check_header req "mcp-name" name ~read:decoded
  | None -> Ok ()

(* 2025-11-25 and 2025-06-18 *)

(* Every request but the first says which revision the two have agreed on. The
   server does not know: it keeps nothing between two requests. *)
let check_legacy req =
  match Request.header version_header req with
  | Some version when List.mem version Revision.legacy -> Ok ()
  | Some version -> Error (invalid ("Unsupported protocol version: " ^ version))
  | None -> mismatch version_header "is missing"

let client_of t req principal : client option =
  Option.map (fun session -> (Access.id t.access principal, session)) (Request.header session_header req)

(* A session is a name that the client gets, and says with everything it sends. It
   is not written down anywhere. All it does is to tell two clients of the same
   caller apart when they take back a call. *)
let initialize t watch id params =
  let reply = Server.initialize t.server watch params in
  let response = respond id reply in
  if Result.is_ok reply then
    Response.with_header session_header (Kirin.Secure_random.random_base64url 32) response
  else response

(* Both *)

let era_of req params : Revision.era =
  if Revision.is_named params || Request.header version_header req = Some Revision.modern then Modern
  else Legacy

let request t req principal id meth params =
  let watch = Watch.start t.on_finished principal meth params in
  let refused error = refuse `Bad_request (Some id) (Watch.refuse watch error) in
  match era_of req params with
  | Modern -> (
    match check_modern req watch meth params with
    | Error error -> refused error
    | Ok () -> (
      match Server.answer t.server watch Modern meth params with
      | Unknown_method error -> refuse `Not_found (Some id) error
      | At_once reply -> respond id reply
      | Work work -> run req id params (fun ~report -> Some (work ~report))))
  | Legacy when String.equal meth "initialize" -> initialize t watch id params
  | Legacy -> (
    match check_legacy req with
    | Error error -> refused error
    | Ok () -> (
      match Server.answer t.server watch Legacy meth params with
      | Unknown_method error -> respond id (Error error)
      | At_once reply -> respond id reply
      | Work work -> (
        match Watch.attempt watch ~what:"the id of the caller" (fun () -> client_of t req principal) with
        | None -> respond id Server.internal_error
        | Some None -> run req id params (fun ~report -> Some (work ~report))
        | Some (Some client) ->
          run req id params (fun ~report -> Calls.run t.calls client id (fun () -> work ~report)))))

(* A client of 2026-07-28 takes a call back by closing its connection. *)
let notification t req principal meth params =
  match era_of req params with
  | Modern -> accepted ()
  | Legacy -> (
    match check_legacy req with
    | Error error -> refuse `Bad_request None error
    | Ok () ->
      if String.equal meth "notifications/cancelled" then
        Option.iter (fun client -> Calls.cancel t.calls client params) (client_of t req principal);
      accepted ())

(* A page of another site can send text or a form without asking first. JSON it
   cannot. *)
let is_json req =
  match Request.content_type req with
  | None -> false
  | Some value ->
    (match String.split_on_char ';' value with
     | media_type :: _ -> String.equal (String.lowercase_ascii (String.trim media_type)) "application/json"
     | [] -> false)

let post t req =
  match Access.check t.access req with
  | Error response -> response
  | Ok _ when not (is_json req) ->
    refuse `Unsupported_media_type None (invalid "The Content-Type has to be application/json")
  | Ok principal -> (
    match Jsonrpc.read (Request.body req) with
    | Error (id, error) -> refuse `Bad_request id error
    | Ok (Request { id; meth; params }) -> request t req principal id meth params
    | Ok (Notification { meth; params }) -> notification t req principal meth params)

(* A client of 2025 may ask with a GET for a stream of what the server says by
   itself: this one says nothing by itself. With a DELETE it may end its session:
   there is nothing to end. *)
let not_allowed _ = Response.with_header "allow" "POST" (Response.empty `Method_not_allowed)

(* A page may send the DELETE, too. Clients understand a 405, but not the network
   error that a browser makes of a request that it was not allowed to send. *)
let methods_for_pages = "POST, DELETE"

let routes ?(path = "/mcp") ?(origins = `Loopback) ?(on_finished = ignore) ~access server =
  Origins.check origins;
  let t = { server; access; on_finished; calls = Calls.create () } in
  let at path answers =
    List.map (fun (meth, handler) -> Kirin.Router.route meth path (Origins.guard origins handler)) answers
  in
  let metadata (path, document) =
    at path [ (`GET, fun _ -> Response.json document); (`OPTIONS, Origins.preflight ~methods:"GET") ]
  in
  at path
    [ (`POST, post t); (`GET, not_allowed); (`DELETE, not_allowed);
      (`OPTIONS, Origins.preflight ~methods:methods_for_pages) ]
  @ Option.fold (Access.metadata access) ~none:[] ~some:metadata
