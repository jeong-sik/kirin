(** Server module - Eio-based HTTP server *)

module Connection = Kirin_http.Connection
module Head = Kirin_http.Head
module Limits = Kirin_http.Limits
module Listener = Kirin_http.Listener

type config = {
  port : int;
  host : string;
  backlog : int;
  max_connections : int;
  limits : Limits.t;
}

let default_config =
  {
    port = 8000;
    host = "0.0.0.0";
    backlog = 128;
    max_connections = 1000;
    limits = Limits.default;
  }

(* "GET /path", for the log. The query can hold what does not belong there. *)
let request_line = function
  | None -> "a request that could not be read"
  | Some { Head.meth; target = Resource target; _ } ->
    Http.Method.to_string meth ^ " " ^ target.path
  | Some { Head.meth; target = Whole_server; _ } -> Http.Method.to_string meth ^ " *"

let with_backtrace exn backtrace =
  Printexc.to_string exn ^ "\n" ^ Printexc.raw_backtrace_to_string backtrace |> String.trim

let explain (failure : Connection.failure) =
  match failure with
  | Raised (exn, backtrace) -> with_backtrace exn backtrace
  | Bad_head _ | Bad_framing _ | Slow_head | Bad_body _ | Slow_handler | Bad_response _ ->
    Format.asprintf "%a" Connection.pp_failure failure

(* The client learns what it did wrong, and only that something is wrong with
   the server. *)
let on_failure head (failure : Connection.failure) =
  let line = request_line head and why = explain failure in
  let message =
    match failure with
    | Raised _ | Bad_response _ ->
      Logger.error "Failed: %s: %s" line why;
      "Internal server error"
    | Slow_handler ->
      Logger.warn "Too slow: %s: %s" line why;
      "Request timeout"
    | Bad_head _ | Bad_framing _ | Slow_head | Bad_body _ ->
      Logger.info "Refused: %s: %s" line why;
      why
  in
  Response.json ~status:(Connection.failure_status failure) (`Assoc [ ("error", `String message) ])

let report head (trouble : Connection.trouble) =
  let line = request_line head in
  match trouble with
  | Not_taken (Lost exn) ->
    Logger.debug "Connection lost: %s: %s" line (Printexc.to_string exn)
  | Not_taken Stalled -> Logger.warn "Connection closed, the client reads nothing: %s" line
  | Not_taken Interrupted ->
    Logger.error "Response cut short: %s: a call of send was cancelled halfway" line
  | Writer_failed failure -> Logger.error "Response cut short: %s: %s" line (explain failure)
  | Upgraded_failed failure ->
    Logger.error "Failed after the upgrade: %s: %s" line (explain failure)
  | No_failure_response failure ->
    Logger.error "No response for a failure: %s: %s" line (explain failure)

let on_event (event : Listener.event) =
  match event with
  | Full n -> Logger.warn "%d connections are open, new ones have to wait" n
  | Cannot_accept exn ->
    Logger.error "Cannot accept a connection, trying again in %gs: %s" Listener.pause
      (Printexc.to_string exn)
  | Failed (exn, backtrace) ->
    Logger.error "Connection ended by a defect: %s" (with_backtrace exn backtrace)

(* Serves the connections of one domain. *)
let listen ~config ~stop ~slots ~env socket handler =
  let clock = Eio.Stdenv.clock env and mono_clock = Eio.Stdenv.mono_clock env in
  let respond request = handler (Request.of_connection request) in
  let share sw =
    Connection.share ~sw ~limits:config.limits ~clock ~mono_clock { respond; on_failure; report }
  in
  Listener.run ~stop ~slots ~on_event ~mono_clock share socket

let never () = fst (Eio.Promise.create ())

(* Pool and Shutdown wait with a deadline on this global clock and raise
   Clock_not_set without it. *)
let set_clock env = Time_compat.set_clock (Eio.Stdenv.clock env :> float Eio.Time.clock_ty Eio.Resource.t)

let serve ?(config = default_config) ?(stop = never ()) ~env ~socket handler =
  set_clock env;
  listen ~config ~stop ~slots:(Listener.slots config.max_connections) ~env socket handler

(* SO_REUSEADDR and SO_REUSEPORT let a new process take over quickly. *)
let listening_socket ~sw ~config net =
  Eio.Net.listen net ~sw ~backlog:config.backlog ~reuse_addr:true ~reuse_port:true
    (`Tcp (Eio.Net.Ipaddr.V4.any, config.port))

let run ?(config = default_config) ?stop ~sw ~env handler =
  let socket = listening_socket ~sw ~config (Eio.Stdenv.net env) in
  Printf.printf "🦒 Kirin running on http://%s:%d\n%!" config.host config.port;
  serve ~config ?stop ~env ~socket handler

let start ?(port = default_config.port) ?(limits = default_config.limits)
    ?(domains = Domain.recommended_domain_count ()) handler =
  Printf.printf "🦒 Kirin scaling up across %d domains (shared socket)...\n%!" domains;
  let config = { default_config with port; limits } in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  (* Set global filesystem for Fs_compat (Eio-native file I/O) *)
  Fs_compat.set_fs (Eio.Stdenv.fs env);
  set_clock env;
  Logger.start sw;
  let socket = listening_socket ~sw ~config (Eio.Stdenv.net env) in
  let stop = never () and slots = Listener.slots config.max_connections in
  let serve_in_this_domain () = listen ~config ~stop ~slots ~env socket handler in
  let serve_in_another_domain () =
    Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) serve_in_this_domain
  in
  Eio.Fiber.all (serve_in_this_domain :: List.init (domains - 1) (fun _ -> serve_in_another_domain))
