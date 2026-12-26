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

(* What all domains of a server count together. *)
type counts = {
  slots : Listener.slots;
  in_the_background : int Atomic.t;
}

let counts config =
  { slots = Listener.slots config.max_connections; in_the_background = Atomic.make 0 }

let what_is_left { slots; in_the_background } =
  Printf.sprintf "Open connections: %d, work in the background: %d"
    (Listener.open_connections slots) (Atomic.get in_the_background)

(* Runs [fn] as long as it needs, but not longer than the server. *)
let background ~sw { in_the_background; _ } fn =
  let run () =
    Atomic.incr in_the_background;
    Fun.protect fn ~finally:(fun () -> Atomic.decr in_the_background)
  in
  if Option.is_some (Eio.Switch.get_error sw) then
    Logger.error "Not done in the background: the server has already stopped"
  else
    Eio.Fiber.fork ~sw (fun () ->
      try run ()
      with exn ->
        let backtrace = Printexc.get_raw_backtrace () in
        (match exn with
         | Eio.Cancel.Cancelled _ when Eio.Fiber.is_cancelled () -> ()
         | _ -> Logger.error "Failed in the background: %s" (with_backtrace exn backtrace));
        (* When it was cancelled, that is what the switch has to see, whatever
           [fn] has made of it. *)
        Eio.Fiber.check ())

(* Serves the connections of one domain. *)
let listen ~config ~leaving ~stop ~counts ~env socket handler =
  let clock = Eio.Stdenv.clock env and mono_clock = Eio.Stdenv.mono_clock env in
  let share sw =
    let server = { Request.leaving; stopping = stop; background = background ~sw counts } in
    let respond request = handler (Request.of_connection ~server request) in
    Connection.share ~sw ~limits:config.limits ~leaving ~clock ~mono_clock
      { respond; on_failure; report }
  in
  Listener.run ~stop ~slots:counts.slots ~on_event ~mono_clock share socket

(* Pool and Health measure time on this global clock. *)
let set_clock env =
  Time_compat.set_clock (Eio.Stdenv.clock env :> float Eio.Time.clock_ty Eio.Resource.t)

let never () = fst (Eio.Promise.create ())

let serve ?(config = default_config) ?(stop = never ()) ~env ~socket handler =
  set_clock env;
  listen ~config ~leaving:stop ~stop ~counts:(counts config) ~env socket handler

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

let stop_on_signal ~sw ~within =
  if not (within > 0.) then invalid_arg "Kirin.Server.stop_on_signal: within <= 0";
  let part = Stop_signals.register ~within () in
  Eio.Switch.on_release sw (fun () -> Stop_signals.unregister part);
  let stop, resolve = Eio.Promise.create () in
  Eio.Fiber.fork_daemon ~sw (fun () ->
    Stop_signals.await ();
    Eio.Promise.resolve resolve ();
    `Stop_daemon);
  stop

let go_on = Stop_signals.go_on

(* What was cancelled has this long to end. The program goes on without what takes
   longer, such as a statement that a database does not answer. *)
let after_cancelling = 1.

(* Listens and serves, until [await_stop] has returned and the steps are over. *)
let run_until await_stop ~config ~on_ready ~sw ~env handler =
  Fs_compat.set_fs (Eio.Stdenv.fs env);
  set_clock env;
  Logger.start sw;
  let sleep = Eio.Time.Mono.sleep (Eio.Stdenv.mono_clock env) in
  let counts = counts config in
  let leaving, leave = Eio.Promise.create () in
  let closed, close = Eio.Promise.create () in
  let serve () =
    Eio.Switch.run ~name:"server" @@ fun server ->
    let socket = listening_socket ~sw:server ~config (Eio.Stdenv.net env) in
    (* Before the next lines, which close it at once when somebody has stopped the server
       while it was looking for its address. *)
    let address = Eio.Net.listening_addr socket in
    (* A client that comes later is refused, and does not wait in the queue of a
       socket that nobody looks at. *)
    Eio.Fiber.fork_daemon ~sw:server (fun () ->
      Eio.Promise.await closed;
      Eio.Net.close socket;
      `Stop_daemon);
    Eio.Fiber.fork_daemon ~sw:server (fun () ->
      on_ready address;
      `Stop_daemon);
    let serve_here () = listen ~config ~leaving ~stop:closed ~counts ~env socket handler in
    let serve_elsewhere () = Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) serve_here in
    Eio.Fiber.all (serve_here :: List.init (config.domains - 1) (fun _ -> serve_elsewhere))
  in
  (* On the switch of the program, so that this function can return although
     something in there does not end. *)
  let enough, set_enough = Eio.Promise.create () in
  let ended =
    Eio.Fiber.fork_promise ~sw (fun () ->
      Eio.Fiber.first serve (fun () -> Eio.Promise.await enough))
  in
  let cancel () =
    Eio.Promise.resolve set_enough ();
    Eio.Cancel.protect @@ fun () ->
    Eio.Fiber.first
      (fun () ->
        match Eio.Promise.await ended with
        | Ok () | Error (Eio.Cancel.Cancelled _) -> ()
        | Error exn -> Logger.error "Failed while it was cancelled: %s" (Printexc.to_string exn))
      (fun () ->
        sleep after_cancelling;
        Logger.error "Going on without what cannot be cancelled. %s" (what_is_left counts))
  in
  let stop_in_steps () =
    await_stop ();
    Logger.info "Stopping";
    Eio.Promise.resolve leave ();
    sleep config.notice;
    Eio.Promise.resolve close ();
    sleep config.grace
  in
  match
    Eio.Fiber.first
      (fun () -> Some (Eio.Promise.await ended))
      (fun () -> stop_in_steps (); None)
  with
  | Some (Ok ()) -> Logger.info "Stopped"
  | Some (Error exn) -> raise exn
  | None ->
    Logger.warn "Cancelling what did not end within %gs. %s" config.grace (what_is_left counts);
    cancel ();
    Logger.info "Stopped"
  | exception exn ->
    let backtrace = Printexc.get_raw_backtrace () in
    cancel ();
    Printexc.raise_with_backtrace exn backtrace

let run ?(config = default_config) ?host ?port ?stop ?(on_ready = announce) ~sw ~env handler =
  let config =
    {
      config with
      host = Option.value host ~default:config.host;
      port = Option.value port ~default:config.port;
    }
  in
  check config;
  let run_until await_stop = run_until await_stop ~config ~on_ready ~sw ~env handler in
  match stop with
  | Some stop -> run_until (fun () -> Eio.Promise.await stop)
  | None ->
    let { notice; grace; cleanup; _ } = config in
    let within = notice +. grace +. after_cancelling +. cleanup in
    let part = Stop_signals.register ~within ~cleanup () in
    Fun.protect ~finally:(fun () -> Stop_signals.unregister part) @@ fun () ->
    if Stop_signals.has_come () then
      Logger.warn "No server is started, because the program was asked to end"
    else run_until Stop_signals.await

let start ?config ?host ?port ?on_ready handler =
  Fun.protect ~finally:go_on @@ fun () ->
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw -> run ?config ?host ?port ?on_ready ~sw ~env handler
