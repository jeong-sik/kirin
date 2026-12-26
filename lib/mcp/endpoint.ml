module Request = Kirin.Request
module Response = Kirin.Response
module Timers = Kirin_http.Timers

type 'p t = { server : 'p Server.t; access : 'p Access.t; sessions : Sessions.t }

(* Long enough for nearly every call, and short enough for the proxies on the
   way, which close a connection that is quiet. *)
let seconds_before_a_stream = 5.

let version_header = "mcp-protocol-version"
let session_header = "mcp-session-id"

let respond id reply = Response.json (Jsonrpc.response id reply)
let refuse status id error = Response.json ~status (Jsonrpc.failure id error)
let invalid why = Jsonrpc.error Invalid_request why
let unknown meth = Jsonrpc.error Method_not_found ("Unknown method: " ^ meth)
let accepted () = Response.empty `Accepted

(* Work that runs functions of the application. The answer is JSON when the
   result is there soon. If not, or if there is progress to report, it is an
   event stream. When the client leaves, the work is cancelled with the
   request. *)
let run req ~principal id params work =
  Request.set_time_limit infinity req;
  let running = Running.start ~fork:(fun fn -> Request.fork fn req) ~principal id params work in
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

(* A proxy may decide by the headers what it lets through. So they have to say
   the same as the body. *)
let check_header ?(read = Fun.id) req name expected =
  let mismatch why = Error (Jsonrpc.error Header_mismatch (Printf.sprintf "The header %s %s" name why)) in
  match Http.Header.get_multi (Request.headers req) name with
  | value :: _ when String.equal (read (String.trim value)) expected -> Ok ()
  | [ _ ] -> mismatch "does not say the same as the body"
  | [] -> mismatch "is missing"
  | _ :: _ :: _ -> mismatch "is there more than once"

let check_modern req meth params =
  let* version = Revision.named params in
  let* () = check_header req version_header version in
  let* () = Revision.check version params in
  let* () = check_header req "mcp-method" meth in
  let named_by =
    match meth with
    | "tools/call" | "prompts/get" -> List.assoc_opt "name" params
    | "resources/read" -> List.assoc_opt "uri" params
    | _ -> None
  in
  match named_by with
  | Some (`String name) -> check_header req "mcp-name" name ~read:decoded
  | Some _ | None -> Ok ()

let modern t req principal : Jsonrpc.message -> Response.t = function
  | Notification _ -> accepted ()
  | Request { id; meth; params } -> (
    match check_modern req meth params with
    | Error error -> refuse `Bad_request (Some id) error
    | Ok () -> (
      match Server.answer t.server Modern meth params with
      | Unknown_method -> refuse `Not_found (Some id) (unknown meth)
      | At_once reply -> respond id reply
      | Work work -> run req ~principal id params (fun call -> Some (work call))))

(* 2025-11-25 and 2025-06-18 *)

let in_session t req principal calls : Jsonrpc.message -> Response.t = function
  | Notification { meth = "notifications/cancelled"; params } -> Calls.cancel calls params; accepted ()
  | Notification _ -> accepted ()
  | Request { id; meth; params } -> (
    match Server.answer t.server Legacy meth params with
    | Unknown_method -> respond id (Error (unknown meth))
    | At_once reply -> respond id reply
    | Work work -> run req ~principal id params (fun call -> Calls.run calls id (fun () -> work call)))

(* Only a request on a connection has a clock. *)
let now req = Option.fold (Request.timers req) ~none:0. ~some:Timers.now

let no_session id = refuse `Not_found id (invalid "There is no such session")

let legacy t req principal (message : Jsonrpc.message) =
  let now = now req and owner = Access.id t.access principal in
  match message with
  | Request { id; meth = "initialize"; params } ->
    let reply = Server.initialize t.server params in
    let response = respond id reply in
    if Result.is_ok reply then
      Response.with_header session_header (Sessions.start t.sessions ~now ~owner) response
    else response
  | Request _ | Notification _ -> (
    let id = match message with Request { id; _ } -> Some id | Notification _ -> None in
    match Request.header version_header req, Request.header session_header req with
    | Some version, _ when not (List.mem version Revision.legacy) ->
      refuse `Bad_request id (invalid ("Unsupported protocol version: " ^ version))
    | _, None ->
      refuse `Bad_request id
        (invalid
           ("There is neither a session, which begins with initialize, nor a _meta for " ^ Revision.modern))
    | _, Some session -> (
      match Sessions.find t.sessions ~now ~owner session with
      | None -> no_session id
      | Some calls -> in_session t req principal calls message))

(* Both *)

let era_of req (message : Jsonrpc.message) : Revision.era =
  let params = match message with Request { params; _ } | Notification { params; _ } -> params in
  if Revision.is_named params || Request.header version_header req = Some Revision.modern then Modern
  else Legacy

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
    | Ok message -> (
      match era_of req message with
      | Modern -> modern t req principal message
      | Legacy -> legacy t req principal message))

let delete t req =
  match Access.check t.access req, Request.header session_header req with
  | Error response, _ -> response
  | Ok _, None -> refuse `Bad_request None (invalid "There is no session to end")
  | Ok principal, Some session ->
    if Sessions.stop t.sessions ~now:(now req) ~owner:(Access.id t.access principal) session then
      Response.empty `No_content
    else no_session None

let methods = "POST, DELETE"

(* A client of 2025 may ask for a stream of what the server says by itself. This
   one says nothing by itself. *)
let get _ = Response.with_header "allow" methods (Response.empty `Method_not_allowed)

let routes ?(path = "/mcp") ?(origins = `Loopback) ~access server =
  Origins.check origins;
  let t = { server; access; sessions = Sessions.create () } in
  let at path answers =
    List.map (fun (meth, handler) -> Kirin.Router.route meth path (Origins.guard origins handler)) answers
  in
  let metadata (path, document) =
    at path [ (`GET, fun _ -> Response.json document); (`OPTIONS, Origins.preflight ~methods:"GET") ]
  in
  at path [ (`POST, post t); (`DELETE, delete t); (`GET, get); (`OPTIONS, Origins.preflight ~methods) ]
  @ Option.fold (Access.metadata access) ~none:[] ~some:metadata
