module Application = Kirin_http.Application
module Listener = Kirin_http.Listener

type t = { on_finished : Finished.t -> unit }

let create ~on_finished = { on_finished }
let id_field = "x-request-id"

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

let for_request { on_finished } ~respond ~on_failure ~peer serve =
  let exchange = Exchange.make (Ip.of_peer peer) in
  let amend (response : Kirin_http.Response.t) =
    { response with headers = Http.Header.replace response.headers id_field exchange.id }
  in
  let on_finished head ({ status; sent; seconds; ending } : Application.finished) =
    let { Exchange.id; client; route; refused } = exchange in
    tell on_finished { Finished.id; client; head; route; status; refused; sent; seconds; ending }
  in
  Exchange.inside exchange (fun () ->
    serve { Application.respond = respond exchange; on_failure; amend; report; on_finished })

let on_event _ (event : Listener.event) =
  match event with
  | Opened | Closed | Not_opened _ -> ()
  | Full n -> Logger.warn "%d connections are open, new ones have to wait" n
  | Cannot_accept exn ->
    Logger.error "Cannot accept a connection, trying again in %gs: %s" Listener.pause
      (Printexc.to_string exn)
  | Failed (exn, backtrace) ->
    Logger.error ~backtrace "Connection ended by a defect: %s" (Printexc.to_string exn)
