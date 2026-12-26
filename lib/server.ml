(** Server module - Eio-based HTTP server *)

module Connection = Kirin_http.Connection
module Head = Kirin_http.Head
module Limits = Kirin_http.Limits
module Listener = Kirin_http.Listener

type config = {
  host : string;
  port : int;
  backlog : int;
  reuse_port : bool;
  domains : int;
  max_connections : int;
  limits : Limits.t;
  notice : float;
  grace : float;
  cleanup : float;
}

let default_config =
  {
    host = "127.0.0.1";
    port = 8000;
    backlog = 128;
    reuse_port = false;
    domains = 1;
    max_connections = 1000;
    limits = Limits.default;
    notice = 0.;
    grace = 8.;
    cleanup = 5.;
  }

let check config =
  let refuse_if wrong what = if wrong then invalid_arg ("Kirin.Server.config: " ^ what) in
  refuse_if (config.port < 0 || config.port > 65535) "port is not between 0 and 65535";
  refuse_if (config.backlog < 1) "backlog < 1";
  refuse_if (config.domains < 1) "domains < 1";
  refuse_if (config.max_connections < 1) "max_connections < 1";
  (* This way round, NaN is refused too. *)
  refuse_if (not (config.notice >= 0.)) "notice < 0";
  refuse_if (not (config.grace >= 0.)) "grace < 0";
  refuse_if (not (config.cleanup > 0.)) "cleanup <= 0"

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

(* Serving *)

(* Runs [fn] as long as it needs, but not longer than the server. *)
let background ~sw fn =
  Eio.Fiber.fork ~sw (fun () ->
    match fn () with
    | () -> ()
    | exception exn when not (Eio.Fiber.is_cancelled ()) ->
      Logger.error "Failed in the background: %s"
        (with_backtrace exn (Printexc.get_raw_backtrace ())))

(* Serves the connections of one domain. *)
let listen ~config ~leaving ~stop ~slots ~env socket handler =
  let clock = Eio.Stdenv.clock env and mono_clock = Eio.Stdenv.mono_clock env in
  let share sw =
    let server = { Request.leaving; stopping = stop; background = background ~sw } in
    let respond request = handler (Request.of_connection ~server request) in
    Connection.share ~sw ~limits:config.limits ~clock ~mono_clock { respond; on_failure; report }
  in
  Listener.run ~leaving ~stop ~slots ~on_event ~mono_clock share socket

(* Pool and Health measure time on this global clock. *)
let set_clock env =
  Time_compat.set_clock (Eio.Stdenv.clock env :> float Eio.Time.clock_ty Eio.Resource.t)

let never () = fst (Eio.Promise.create ())

let serve ?(config = default_config) ?(stop = never ()) ~env ~socket handler =
  set_clock env;
  let slots = Listener.slots config.max_connections in
  listen ~config ~leaving:stop ~stop ~slots ~env socket handler

(* Listening *)

type listen_error =
  | Unknown_host
  | System of Unix.error

exception Cannot_listen of { host : string; port : int; error : listen_error }

let () =
  Printexc.register_printer (function
    | Cannot_listen { host; port; error } ->
      let why =
        match error with
        | Unknown_host -> "there is no address for this name"
        | System error -> Unix.error_message error
      in
      Some (Printf.sprintf "cannot listen on %S, port %d: %s" host port why)
    | _ -> None)

let is_v4 ip = Eio.Net.Ipaddr.fold ip ~v4:(fun _ -> true) ~v6:(fun _ -> false)

(* A name can have several addresses: localhost often has 127.0.0.1 and ::1. *)
let address net ~host ~port =
  let found =
    match Eio.Net.getaddrinfo_stream net host with
    | found -> found
    (* Eio raises this since 1.6. Before, it returned the empty list. *)
    | exception Eio.Io (Eio.Net.E _, _) -> []
  in
  let addresses = List.filter_map (function `Tcp (ip, _) -> Some ip | `Unix _ -> None) found in
  match List.find_opt is_v4 addresses, addresses with
  | Some ip, _ | None, ip :: _ -> `Tcp (ip, port)
  | None, [] -> raise (Cannot_listen { host; port; error = Unknown_host })

let listening_socket ~sw ~config net =
  let { host; port; backlog; reuse_port; _ } = config in
  let address = address net ~host ~port in
  (* [reuse_addr]: connections of the program that was here before may still be
     ending. They would keep the port for a minute or more. *)
  try Eio.Net.listen net ~sw ~backlog ~reuse_addr:true ~reuse_port address
  with exn -> (
    match Listener.unix_error exn with
    | Some error -> raise (Cannot_listen { host; port; error = System error })
    | None -> raise exn)

let url : Eio.Net.Sockaddr.stream -> string = function
  | `Unix path -> "unix:" ^ path
  | `Tcp (ip, port) ->
    let host = Format.asprintf (if is_v4 ip then "%a" else "[%a]") Eio.Net.Ipaddr.pp ip in
    Printf.sprintf "http://%s:%d" host port

let announce address = Printf.printf "🦒 Kirin running on %s\n%!" (url address)

(* Stopping *)

(* The status that a shell has for a program that SIGINT ended. *)
let interrupted = 130

(* Without a handler, SIGALRM ends the process. That works also when nothing in
   the process does. *)
let set_alarm seconds =
  Sys.set_signal Sys.sigalrm Signal_default;
  let status = { Unix.it_interval = 0.; it_value = seconds } in
  ignore (Unix.setitimer ITIMER_REAL status : Unix.interval_timer_status)

let no_alarm = 0.

let stop_on_signal ~sw ~within =
  if not (within > 0.) then invalid_arg "Kirin.Server.stop_on_signal: within <= 0";
  let stop, resolve = Eio.Promise.create () in
  let asked = Atomic.make false and came = Eio.Condition.create () in
  (* This runs in the middle of anything, in any domain. Of Eio it may call
     [Condition.broadcast] and nothing else. *)
  let on_signal signal =
    if not (Atomic.exchange asked true) then begin
      if within < infinity then set_alarm within;
      Eio.Condition.broadcast came
    end
    else if signal = Sys.sigint then Unix._exit interrupted
  in
  let before =
    List.map
      (fun signal -> (signal, Sys.signal signal (Signal_handle on_signal)))
      [ Sys.sigterm; Sys.sigint ]
  in
  Eio.Switch.on_release sw (fun () ->
    List.iter (fun (signal, behaviour) -> Sys.set_signal signal behaviour) before;
    if Atomic.get asked then set_alarm no_alarm);
  Eio.Fiber.fork_daemon ~sw (fun () ->
    Eio.Condition.loop_no_mutex came (fun () -> if Atomic.get asked then Some () else None);
    Eio.Promise.resolve resolve ();
    `Stop_daemon);
  stop

let run ?(config = default_config) ?host ?port ?stop ?(on_ready = announce) ~sw ~env handler =
  let config =
    {
      config with
      host = Option.value host ~default:config.host;
      port = Option.value port ~default:config.port;
    }
  in
  check config;
  (* This comes first, because a switch undoes the last thing first: the alarm
     has to be there while everything else is undone. *)
  let stop =
    match stop with
    | Some stop -> stop
    | None -> stop_on_signal ~sw ~within:(config.notice +. config.grace +. config.cleanup)
  in
  Fs_compat.set_fs (Eio.Stdenv.fs env);
  set_clock env;
  Logger.start sw;
  let slots = Listener.slots config.max_connections in
  let leaving, leave = Eio.Promise.create () in
  let closed, close = Eio.Promise.create () in
  Eio.Switch.run ~name:"server" @@ fun server ->
  let socket = listening_socket ~sw:server ~config (Eio.Stdenv.net env) in
  let serve_here () = listen ~config ~leaving ~stop:closed ~slots ~env socket handler in
  let serve_elsewhere () = Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) serve_here in
  let serve () =
    Eio.Fiber.all
      ((fun () -> on_ready (Eio.Net.listening_addr socket))
       :: serve_here
       :: List.init (config.domains - 1) (fun _ -> serve_elsewhere))
  in
  let stop_in_steps () =
    let sleep = Eio.Time.Mono.sleep (Eio.Stdenv.mono_clock env) in
    Eio.Promise.await stop;
    Logger.info "Stopping";
    Eio.Promise.resolve leave ();
    sleep config.notice;
    Eio.Promise.resolve close ();
    (* A client that comes now is refused, and does not wait in the queue of a
       socket that nobody looks at. *)
    Eio.Net.close socket;
    sleep config.grace;
    Logger.warn "Cancelling what did not end within %gs. Open connections: %d" config.grace
      (Listener.open_connections slots)
  in
  Eio.Fiber.first serve stop_in_steps;
  Logger.info "Stopped"

let start ?config ?host ?port ?on_ready handler =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw -> run ?config ?host ?port ?on_ready ~sw ~env handler
