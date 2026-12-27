module Application = Kirin_http.Application
module Listener = Kirin_http.Listener

type t = {
  on_finished : Finished.t -> unit;
  metrics : Server_metrics.t option;
  tracer : Trace.t option;
}

let create ~on_finished ~metrics ~tracer =
  { on_finished; metrics = Option.map Server_metrics.create metrics; tracer }

let id_field = "x-request-id"

(* [fn ()], which [during] counts when there is somebody to count for. *)
let counted { metrics; _ } during fn =
  match metrics with
  | Some metrics -> during metrics fn
  | None -> fn ()

let while_open t ~max_connections ~load fn =
  counted t (fun metrics -> Server_metrics.while_open metrics ~max_connections ~load) fn

let during_background t fn = counted t Server_metrics.during_background fn

(* What the client cannot be told, so nobody but the log learns of it. *)
let report head (trouble : Application.trouble) =
  let log what failure =
    let why, backtrace = Failures.explain failure in
    Logger.error ?backtrace "%s: %s: %s" what (Asked_for.line_of_head head) why
  in
  match trouble with
  | Writer_failed failure -> log "Response cut short" failure
  | Upgraded_failed failure -> log "Failed after the upgrade" failure
  | No_failure_response failure -> log "No response for a failure" failure

(* The request is over, so nobody is left to cancel this, or to take an exception. *)
let tell on_finished request =
  Eio.Cancel.protect @@ fun () ->
  try on_finished request
  with exn ->
    let backtrace = Printexc.get_raw_backtrace () in
    Logger.error ~backtrace "on_finished failed: %s" (Printexc.to_string exn)

let is_event_stream (response : Kirin_http.Response.t) =
  Option.map Header_value.main (Http.Header.get response.headers "content-type")
  = Some "text/event-stream"

(* The function of a body runs when the handler has returned. *)
let count_body t (response : Kirin_http.Response.t) =
  match response.body with
  | Upgrade run ->
    let run connection = counted t Server_metrics.during_upgrade (fun () -> run connection) in
    { response with body = Upgrade run }
  | Stream { length; write } when is_event_stream response ->
    let write streamed = counted t Server_metrics.during_events (fun () -> write streamed) in
    { response with body = Stream { length; write } }
  | Stream _ | String _ -> response

(* [fn], with the span of a request that begins now. *)
let traced { tracer; _ } ~clock fn =
  match tracer with
  | Some tracer -> Span.for_request tracer ~clock (fun span -> fn (Some span))
  | None -> fn None

let end_span span (request : Finished.t) =
  Span.answered span ~seconds:request.seconds ?error:(Otel_request.error request)
    (Otel_request.name request) (Otel_request.attributes request)

let for_request t ~clock ~respond ~on_failure ~peer serve =
  traced t ~clock @@ fun span ->
  let exchange = Exchange.make (Ip.of_peer peer) in
  let amend (response : Kirin_http.Response.t) =
    { response with headers = Http.Header.replace response.headers id_field exchange.id }
  in
  let on_finished head ({ status; sent; seconds; ending } : Application.finished) =
    let { Exchange.id; client; route; refused } = exchange in
    let request = { Finished.id; client; head; route; status; refused; sent; seconds; ending } in
    Option.iter (fun metrics -> Server_metrics.finished metrics request) t.metrics;
    tell t.on_finished request;
    Option.iter (fun span -> end_span span request) span
  in
  let on_failure head (failure : Application.failure) =
    (match failure with
     | Full why -> Option.iter (fun metrics -> Server_metrics.refused metrics why) t.metrics
     | Bad_head _ | Bad_framing _ | Slow_head | Bad_body _ | Slow_handler | Raised _
     | Bad_response _ -> ());
    on_failure head failure
  in
  let respond (request : Application.request) =
    Option.iter (fun span -> Span.asked span request.head.headers) span;
    count_body t (respond exchange request)
  in
  counted t Server_metrics.during_request @@ fun () ->
  Exchange.inside exchange @@ fun () ->
  serve { Application.respond; on_failure; amend; report; on_finished }

let on_event t (event : Listener.event) =
  Option.iter (fun metrics -> Server_metrics.on_event metrics event) t.metrics;
  match event with
  | Opened | Closed | Not_opened _ -> ()
  | Full n -> Logger.warn "%d connections are open, new ones have to wait" n
  | Not_secured (peer, failure) ->
    Logger.info "No TLS with %s: %s"
      (Option.fold (Ip.of_peer peer) ~none:"a Unix socket" ~some:Ip.to_string)
      (Format.asprintf "%a" Kirin_http.Secure.pp_failure failure)
  | Cannot_accept exn ->
    Logger.error "Cannot accept a connection, trying again in %gs: %s" Listener.pause
      (Printexc.to_string exn)
  | Failed (exn, backtrace) ->
    Logger.error ~backtrace "Connection ended by a defect: %s" (Printexc.to_string exn)
