(** Server module - Eio-based HTTP server *)

(** Server configuration *)
type config = {
  port : int;
  host : string;
  backlog : int;
  request_timeout : float;  (** Timeout for individual requests in seconds *)
  write_timeout : float;  (** How long the connection may take nothing of a response, in seconds *)
  max_body_size : int;  (** Maximum request body size in bytes. Default 10 MB. *)
}

let default_config = {
  port = 8000;
  host = "0.0.0.0";
  backlog = 128;
  request_timeout = 30.0;  (** 30 seconds default request timeout *)
  write_timeout = 60.0;
  max_body_size = 10_485_760;  (** 10 MB *)
}

(** [resp], or a generic 500 when one of its headers contains CR, LF or NUL.
    Written as is, such a header would end its line early and the rest of
    the value would reach the client as another header. The Response
    constructors refuse these headers already; this catches a response
    whose record or headers were built without them. *)
let refuse_unsafe_headers request resp =
  match Response.unsafe_header_name (Response.headers resp) with
  | None -> resp
  | Some name ->
    Logger.error "Response header %S contains CR, LF or NUL, sent 500 instead: %s %s"
      name
      (Http.Method.to_string (Cohttp.Request.meth request))
      (Cohttp.Request.resource request);
    Response.make
      ~status:`Internal_server_error
      ~headers:(Cohttp.Header.of_list [("content-type", "application/json")])
      (`String "{\"error\":\"Internal server error\"}")

(* HIGH-RISK-UNREVIEWED: request framing on keep-alive connections.

   Cohttp_eio.Server reads the next request from the same buffer the body
   reader uses, as soon as the response is written. Body bytes a handler did
   not read would be parsed as the start of the next request on that
   connection. So the server reads and drops the rest of every body: before
   the response when the handler is done with the body, after it when a
   streaming response may still read it. A connection whose body cannot be
   finished is closed after its response instead of being reused. *)

(** How a request body ended. *)
type body_end =
  | Read_to_end  (** every byte of the body was read; the connection can be reused *)
  | Left_unread  (** bytes may remain; the connection must close after the response *)

(** When the server settles the request body, decided once the handler has
    returned. *)
type body_plan =
  | Settled of body_end
      (** Before the response, so its headers can say whether the
          connection stays open. *)
  | Drain_after_response
      (** After the response: a streaming response runs after the handler
          returns and may still read the body. *)

(** Raised after a response is flushed, to end the connection. [on_error]
    ignores it. *)
exception Close_after_response

(** Fails the switch of a connection whose client closed it, or took nothing
    for [config.write_timeout] seconds. [on_error] ignores it: the first is no
    error, and the second is logged where it is found. *)
exception Client_gone

(** The body of a request, by its headers. *)
type request_body =
  | Absent
      (** Neither Content-Length nor Transfer-Encoding: there is no body
          (RFC 9112 §6.3). cohttp would wait for one until the client closes
          the connection. *)
  | Sized of int  (** One valid Content-Length. *)
  | Uncertain
      (** cohttp and the client may disagree on where the body ends. cohttp
          ignores the body of a GET, takes a malformed chunk for the last
          one, forgets its place in a chunk when a read is cancelled, and
          picks one of several lengths. What follows could be the rest of the
          body, so the connection is not used for another request. *)

let request_body request =
  let values = Http.Header.get_multi (Http.Request.headers request) in
  match values "transfer-encoding", values "content-length" with
  | [], [] -> Absent
  | [], [ length ] when Response_writer.is_length length -> (
      match int_of_string_opt length, Http.Request.has_body request with
      | Some 0, _ -> Absent
      | Some n, (`Yes | `Unknown) -> Sized n
      | Some _, `No | None, _ -> Uncertain)
  | _ :: _, _ | [], _ :: _ -> Uncertain

(** Read what the handler left of the request body and drop it. Gives up,
    leaving the rest unread, after [config.max_body_size] more bytes or
    [config.request_timeout] seconds. *)
let drain_body ~clock ~config body_buf =
  let rec drop dropped =
    if Eio.Buf_read.at_end_of_input body_buf then Read_to_end
    else
      let n = Eio.Buf_read.buffered_bytes body_buf in
      if dropped + n > config.max_body_size then Left_unread
      else begin
        Eio.Buf_read.consume body_buf n;
        drop (dropped + n)
      end
  in
  match Eio.Time.with_timeout clock config.request_timeout (fun () -> Ok (drop 0)) with
  | Ok body_end -> body_end
  | Error `Timeout -> Left_unread

(** [true] when the client asked to wait for "100 Continue" before it sends
    the body. *)
let expects_continue request =
  match Http.Header.get (Http.Request.headers request) "expect" with
  | None -> false
  | Some value ->
    String.split_on_char ',' value
    |> List.exists (fun e -> String.lowercase_ascii (String.trim e) = "100-continue")

(** [true] when nothing is left to read of the body, found without reading. *)
let body_ended body body_buf =
  match body with
  | Absent -> true
  | Sized n -> Eio.Buf_read.consumed_bytes body_buf = n
  | Uncertain -> Eio.Buf_read.eof_seen body_buf && Eio.Buf_read.buffered_bytes body_buf = 0

(** Settles what is left of the body once nothing else will read it.

    The server never sends "100 Continue". A client that asked for it either
    still waits to send the body or sent it after a timer, so reading could
    wait for bytes that never come, and the next bytes may be either the body
    or the next request. As Go's net/http does, such a connection is not
    drained and closes after the response unless the body was already read
    to its end.

    A body with an uncertain end is read too, though the connection closes:
    the operating system discards the response when a connection is closed
    while the client still sends. *)
let settle_body ~clock ~config request body body_buf =
  let settled =
    if body_ended body body_buf then Read_to_end
    else if expects_continue request then Left_unread
    else drain_body ~clock ~config body_buf
  in
  match body with
  | Absent | Sized _ -> settled
  | Uncertain -> Left_unread

(** Decides when to settle the body of [request]. [streams] says that the
    response body is still to be produced, by code that may read the request
    body. A request that does not keep the connection alive is never drained:
    the connection ends after its response anyway. *)
let plan_body ~clock ~config request body body_buf ~streams =
  if not (Http.Request.is_keep_alive request) then Settled Left_unread
  else
    match body, streams with
    | Uncertain, true -> Settled Left_unread
    | (Absent | Sized _), true -> Drain_after_response
    | (Absent | Sized _ | Uncertain), false ->
      Settled (settle_body ~clock ~config request body body_buf)

let on_server_error ~where = function
  | Close_after_response | Client_gone -> ()
  (* Handlers and body writers do not get here, so this is the connection
     itself: its client vanished while something was written to it. *)
  | Eio.Io _ as exn -> Logger.debug "Connection lost: %s" (Printexc.to_string exn)
  | exn -> Logger.error "%s: %s" where (Printexc.to_string exn)

(** "GET /path", for log lines. *)
let request_line request =
  Printf.sprintf "%s %s"
    (Http.Method.to_string (Http.Request.meth request))
    (Http.Request.resource request)

(** Ends a connection whose client is gone, and with it every fiber that
    works for the client. Raising from the response writer would not do:
    [Eio.Buf_write.with_flow] flushes once more when its function raises, and
    that flush would wait for the same client. *)
let drop_connection connection_sw =
  Eio.Switch.fail connection_sw Client_gone;
  (* The caller runs in the switch that failed, so this raises [Cancelled],
     except inside [Eio.Cancel.protect]. *)
  Eio.Fiber.check ();
  raise Client_gone

(** Waits until the client's connection took everything written so far, as
    long as it takes something every [config.write_timeout] seconds. A client
    that stopped reading would otherwise hold the connection, and what the
    response body has open, for as long as it likes.

    What is measured is the operating system's buffer for the connection. It
    has room again only after the client read a good part of it, so a client
    that reads less than that part within the time counts as stalled. *)
let rec flush_within ~clock ~config ~connection_sw request oc =
  let waiting = Eio.Buf_write.pending_bytes oc in
  match
    Eio.Time.with_timeout clock config.write_timeout (fun () -> Ok (Eio.Buf_write.flush oc))
  with
  | Ok () -> ()
  | Error `Timeout when Eio.Buf_write.pending_bytes oc < waiting ->
    flush_within ~clock ~config ~connection_sw request oc
  | Error `Timeout ->
    Logger.warn "The client took no data for %gs, connection closed: %s"
      config.write_timeout (request_line request);
    drop_connection connection_sw

(** How much of what a client sends during a response {!while_connected} reads
    ahead, in bytes. *)
let read_ahead_limit = 64 * 1024

(** Runs [write], which sends a streamed body, and stops it when the client
    closes the connection. Without this a writer that waits for its next
    chunk, such as an event stream, would learn of it only from a later
    [send], and would hold its subscription until then.

    The end of the connection is found by reading from it, so nothing else
    may read from [ic] meanwhile: the request body has to be read to its end.
    What the client sends now is its next request; it stays in [ic]. A client
    that sends more than {!read_ahead_limit} before it has the response is
    not watched any further, so that it cannot make the server hold more. A
    client that closes only its sending side counts as gone, as it does for
    nginx and for hyper. *)
let while_connected ~connection_sw ic write =
  let rec watch () =
    let buffered = Eio.Buf_read.buffered_bytes ic in
    if buffered >= read_ahead_limit then Eio.Fiber.await_cancel ()
    else begin
      Eio.Buf_read.ensure ic (buffered + 1);
      watch ()
    end
  in
  Eio.Fiber.first write (fun () ->
    (* A connection that cannot be read from is as good as closed, whatever
       the reason: reset, timed out, or its network gone. *)
    try watch () with End_of_file | Eio.Io _ -> drop_connection connection_sw)

let json_error status message =
  Response.json ~status (`Assoc [ ("error", `String message) ])

(** Convert Kirin handler to cohttp-eio handler *)
let make_cohttp_handler ~clock ~config (handler : Router.handler) =
  (* Cohttp_eio.Server.conn = ((switch, peer address), connection id) *)
  fun ((connection_sw, peer), _) request body ->
    (* Create Kirin request with raw body source (Zero-Copy) *)
    (* Cohttp_eio passes body as Flow source, convert to Buf_read.
       max_size enforces the body limit; Buf_read.Buffer_limit_exceeded
       is raised lazily when the handler reads beyond the limit. *)
    let announced = request_body request in
    let body =
      match announced with
      | Absent -> Eio.Flow.string_source ""
      | Sized _ | Uncertain -> (body :> Eio.Flow.source_ty Eio.Resource.t)
    in
    let body_buf = Eio.Buf_read.of_flow body ~initial_size:4096 ~max_size:config.max_body_size in
    let req = Request.make ~peer ~raw:request ~body_source:body_buf in
    let meth = Http.Request.meth request in
    let version = Http.Request.version request in
    let framing resp = Response_writer.framing ~meth ~version resp in

    (* Call handler with request timeout to prevent hanging requests *)
    let handle_with_timeout () : Response.t =
      (* with_timeout expects fn to return result type *)
      match Eio.Time.with_timeout clock config.request_timeout (fun () ->
        Ok (refuse_unsafe_headers request (handler req))
      ) with
      | Ok resp -> resp
      | Error `Timeout ->
          Logger.warn "Request timeout after %.1fs: %s"
            config.request_timeout (request_line request);
          json_error `Gateway_timeout "Request timeout"
    in

    let resp, body_plan =
      match handle_with_timeout () with
      | resp ->
        let streams = Response_writer.runs_writer (framing resp) resp in
        (resp, plan_body ~clock ~config request announced body_buf ~streams)
      | exception Eio.Buf_read.Buffer_limit_exceeded ->
        Logger.warn "Request body too large (limit %d bytes): %s"
          config.max_body_size (request_line request);
        ( Response.json ~status:`Request_entity_too_large
            (`Assoc
              [ ("error", `String "Request body too large");
                ("max_bytes", `Int config.max_body_size) ]),
          Settled Left_unread )
      | exception exn ->
        (* When this connection is being cancelled, unwind: a 500 would keep
           a cancelled request running. The exception alone does not tell.
           [Cancelled] also comes out of other work the handler waited for,
           such as a job that someone stopped, and is then an error like any
           other; let out here, it would end the server. *)
        Eio.Fiber.check ();
        (* A handler exception becomes a generic 500. Without this arm it
           escapes to cohttp-eio, which writes no response and drops the
           connection, so the client sees a reset instead of a status. The
           exception text goes to the server log only. The handler may have
           stopped anywhere in the body, so the connection closes after the
           500. *)
        Logger.error "Unhandled handler exception on %s: %s"
          (request_line request) (Printexc.to_string exn);
        (json_error `Internal_server_error "Internal server error", Settled Left_unread)
    in

    let framing = framing resp in
    let closes =
      match body_plan, framing with
      | Settled Left_unread, _ | _, Response_writer.Until_close -> true
      | ( (Settled Read_to_end | Drain_after_response),
          (Response_writer.No_content | Sized _ | Chunked) ) ->
        Response_writer.asks_to_close resp
    in
    let respond ic oc =
      let write_body () =
        Response_writer.write_body
          ~flush:(flush_within ~clock ~config ~connection_sw request)
          oc framing resp
      in
      (match
         if Response_writer.runs_writer framing resp && body_ended announced body_buf
         then while_connected ~connection_sw ic write_body
         else write_body ()
       with
       | () -> ()
       | exception exn ->
         (* When the client has left, or the server stops, whatever the writer
            raised follows from that. *)
         Eio.Fiber.check ();
         (* The status line is out, so the error cannot become a 500. Closing
            before the promised end is how the client learns that the body
            is not complete. *)
         Logger.error "Response body cut short on %s: %s"
           (request_line request) (Printexc.to_string exn);
         (* What was sent before the failure still goes to the client.
            [Eio.Buf_write.with_flow], which the exception passes next, would
            wait for a client that stopped reading without any limit. *)
         flush_within ~clock ~config ~connection_sw request oc;
         raise Close_after_response);
      if closes then raise Close_after_response;
      match body_plan with
      | Settled (Read_to_end | Left_unread) -> ()
      | Drain_after_response -> (
          match settle_body ~clock ~config request announced body_buf with
          | Read_to_end -> ()
          | Left_unread -> raise Close_after_response)
    in
    `Expert (Response_writer.head ~meth ~version ~closes framing resp, respond)

let make_cohttp_server ~clock ~config handler =
  Cohttp_eio.Server.make_response_action ~callback:(make_cohttp_handler ~clock ~config handler) ()

(** Serve [handler] on [socket], which the caller is already listening on. *)
let serve ?(config = default_config) ~env ~socket handler =
  let clock = Eio.Stdenv.clock env in
  (* Pool and Shutdown wait with a deadline on this global clock and raise
     Clock_not_set without it; [start] sets it the same way. *)
  Time_compat.set_clock (clock :> float Eio.Time.clock_ty Eio.Resource.t);
  let server = make_cohttp_server ~clock ~config handler in
  Cohttp_eio.Server.run socket server ~on_error:(on_server_error ~where:"Server error")

(** Run the server with given handler *)
let run ?(config = default_config) ~sw ~env handler =
  let net = Eio.Stdenv.net env in
  let addr = `Tcp (Eio.Net.Ipaddr.V4.any, config.port) in
  (* Enable SO_REUSEPORT/ADDR to allow fast restarts and multicore sharing *)
  let socket = Eio.Net.listen net ~sw ~backlog:config.backlog ~reuse_addr:true ~reuse_port:true addr in

  Printf.printf "🦒 Kirin running on http://%s:%d\n%!" config.host config.port;

  serve ~config ~env ~socket handler

(** Main entry point - sets up Eio and runs multicore server

    In OCaml 5, we use Domain_manager to distribute request handling across cores.
    Shared-socket pattern is used for optimal efficiency.
*)
let start ?(port = default_config.port) ?(request_timeout = default_config.request_timeout)
    ?(write_timeout = default_config.write_timeout) ?(max_body_size = default_config.max_body_size)
    ?(domains = Domain.recommended_domain_count ()) handler =
  Printf.printf "🦒 Kirin scaling up across %d domains (shared socket)...\n%!" domains;

  let config = { default_config with
    port;
    request_timeout;
    write_timeout;
    max_body_size;
  } in

  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->

  (* Set global filesystem for Fs_compat (Eio-native file I/O) *)
  Fs_compat.set_fs (Eio.Stdenv.fs env);

  (* Set global clock for Time_compat (Eio-native timestamps) *)
  let clock = Eio.Stdenv.clock env in
  Time_compat.set_clock clock;

  (* Start Async Logger (Phase 30) *)
  Logger.start sw;

  let net = Eio.Stdenv.net env in
  let domain_mgr = Eio.Stdenv.domain_mgr env in

  let addr = `Tcp (Eio.Net.Ipaddr.V4.any, port) in
  (* Enable SO_REUSEPORT/ADDR to allow fast restarts and multicore sharing *)
  let socket = Eio.Net.listen net ~sw ~backlog:config.backlog ~reuse_addr:true ~reuse_port:true addr in

  (* Ensure socket is closed when switch finishes *)
  Eio.Switch.on_release sw (fun () -> Eio.Net.close socket);

  let server = make_cohttp_server ~clock ~config handler in

  let run_worker () =
    try
      Cohttp_eio.Server.run socket server
        ~on_error:(on_server_error
                     ~where:(Printf.sprintf "Worker error on domain %d" (Domain.self () :> int)))
    with
    | Eio.Cancel.Cancelled _ as e -> raise e
    | e ->
      Logger.error "Fatal worker error: %s" (Printexc.to_string e)
  in

  (* Spawn workers on separate domains *)
  let workers = List.init (domains - 1) (fun _ ->
    fun () -> Eio.Domain_manager.run domain_mgr run_worker
  ) in

  (* Run workers in parallel including the current domain *)
  Eio.Fiber.all (List.map (fun f -> f) workers @ [run_worker]);
  ()