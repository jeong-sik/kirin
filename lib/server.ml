(** Server module - Eio-based HTTP server *)

module Connection = Kirin_http.Connection
module Limits = Kirin_http.Limits
module Listener = Kirin_http.Listener
module Load = Kirin_http.Load
module Secure = Kirin_http.Secure

type http2 = [ `Never | `With_tls | `Always ]

type config = {
  host : string;
  port : int;
  tls : Secure.t option;
  http2 : http2;
  backlog : int;
  reuse_port : bool;
  domains : int;
  max_connections : int;
  max_requests : int;
  max_unsent : int;
  limits : Limits.t;
  notice : float;
  grace : float;
  cleanup : float;
  on_finished : Finished.t -> unit;
  metrics : Metrics.t option;
  tracer : Trace.t option;
}

let mebibyte = 1024 * 1024

let default_config =
  {
    host = "127.0.0.1";
    port = 8000;
    tls = None;
    http2 = `With_tls;
    backlog = 128;
    reuse_port = false;
    domains = 1;
    max_connections = 1000;
    max_requests = 10_000;
    max_unsent = 256 * mebibyte;
    limits = Limits.default;
    notice = 0.;
    grace = 8.;
    cleanup = 5.;
    on_finished = Logger.finished;
    metrics = None;
    tracer = None;
  }

let check config =
  let refuse_if wrong what = if wrong then invalid_arg ("Kirin.Server.config: " ^ what) in
  refuse_if (config.port < 0 || config.port > 65535) "port is not between 0 and 65535";
  refuse_if (config.backlog < 1) "backlog < 1";
  refuse_if (config.domains < 1) "domains < 1";
  refuse_if (config.max_connections < 1) "max_connections < 1";
  refuse_if (config.max_requests < 1) "max_requests < 1";
  refuse_if (config.max_unsent < 1) "max_unsent < 1";
  (* This way round, NaN is refused too. *)
  refuse_if (not (config.notice >= 0.)) "notice < 0";
  refuse_if (not (config.grace >= 0.)) "grace < 0";
  refuse_if (not (config.cleanup > 0.)) "cleanup <= 0"

let accept_field = "accept"

let answer = Failures.answered

(* This is for what goes wrong around the handler: the request cannot be read, its
   time is over and no middleware has asked for the response, the body of the
   response fails before it begins. *)
let on_failure head failure =
  let accept =
    Option.bind head (fun (head : Kirin_http.Head.t) -> Http.Header.get head.headers accept_field)
  in
  Response.to_http ?accept (Failures.response ~line:(Asked_for.line_of_head head) failure)

(* Serving *)

(* What all domains of a server share. *)
type counts = {
  slots : Listener.slots;
  load : Load.t;
  in_the_background : int Atomic.t;
  observer : Observer.t;
}

let counts { max_connections; max_requests; max_unsent; on_finished; metrics; tracer; _ } =
  {
    slots = Listener.slots max_connections;
    load = Load.create ~requests:max_requests ~unsent:max_unsent;
    in_the_background = Atomic.make 0;
    observer = Observer.create ~on_finished ~metrics ~tracer;
  }

let while_open { observer; load; _ } { max_connections; _ } fn =
  Observer.while_open observer ~max_connections ~load fn

let what_is_left { slots; in_the_background; _ } =
  Printf.sprintf "Open connections: %d, work in the background: %d"
    (Listener.open_connections slots) (Atomic.get in_the_background)

(* Runs [fn] as long as it needs, but not longer than the server. *)
let background ~sw { in_the_background; observer; _ } fn =
  let run () =
    Observer.during_background observer @@ fun () ->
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
         | _ -> Logger.error ~backtrace "Failed in the background: %s" (Printexc.to_string exn));
        (* When it was cancelled, that is what the switch has to see, whatever
           [fn] has made of it. *)
        Eio.Fiber.check ())

(* Serves the connections of one domain. *)
let listen ~config ~leaving ~stop ~counts ~env socket handler =
  let clock = Eio.Stdenv.clock env and mono_clock = Eio.Stdenv.mono_clock env in
  let { slots; load; observer; _ } = counts and { limits; tls; http2; _ } = config in
  let http2 =
    match http2 with
    | `Never -> false
    | `With_tls -> Option.is_some tls
    | `Always -> true
  in
  (* Around all that uses it. *)
  Calls.with_here @@ fun home ->
  let share sw =
    let server = { Request.leaving; stopping = stop; background = background ~sw counts } in
    let respond exchange request =
      let req = Request.of_connection ~server ~exchange ~home request in
      Response.to_http ?accept:(Request.header accept_field req) (answer handler req)
    in
    Connection.share ~sw ~limits ~load ~leaving ~clock ~mono_clock ?secure:tls ~http2
      (Observer.for_request observer ~clock:(Span.clock ~clock ~mono_clock) ~respond ~on_failure)
  in
  Listener.run share socket ~stop ~slots ~mono_clock ~on_event:(Observer.on_event observer)

(* Pool and Health measure time on this global clock. *)
let set_clock env =
  Time_compat.set_clock (Eio.Stdenv.clock env :> float Eio.Time.clock_ty Eio.Resource.t)

(* [fn], while the spans go to whom they are for. *)
let exporting { tracer; _ } ~env fn =
  match tracer with
  | None -> fn ()
  | Some tracer ->
    Trace.exporting tracer fn ~clock:(Eio.Stdenv.clock env) ~mono_clock:(Eio.Stdenv.mono_clock env)

let a_minute = 60.

(* [fn], while somebody looks after the certificate. When that fails the server goes on
   with the certificate that it has. *)
let with_certificate { tls; _ } ~env fn =
  let clock = (Eio.Stdenv.clock env :> float Eio.Time.clock_ty Eio.Resource.t) in
  let on_problem problem = Logger.error "TLS: %s" problem in
  let rec look_after (secure : Secure.t) =
    match secure.watch ~clock ~on_problem with
    | () -> Eio.Fiber.await_cancel ()
    | exception exn ->
      let backtrace = Printexc.get_raw_backtrace () in
      Eio.Fiber.check ();
      Logger.error ~backtrace "Nobody looks after the certificate for a minute: %s"
        (Printexc.to_string exn);
      Eio.Time.sleep clock a_minute;
      look_after secure
  in
  match tls with
  | None -> fn ()
  | Some secure -> Eio.Fiber.first fn (fun () -> look_after secure)

let never () = fst (Eio.Promise.create ())

let serve ?(config = default_config) ?(stop = never ()) ~env ~socket handler =
  set_clock env;
  let counts = counts config in
  exporting config ~env @@ fun () ->
  while_open counts config @@ fun () ->
  with_certificate config ~env @@ fun () ->
  listen ~config ~leaving:stop ~stop ~counts ~env socket handler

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

let url { tls; _ } : Eio.Net.Sockaddr.stream -> string = function
  | `Unix path -> "unix:" ^ path
  | `Tcp (ip, port) ->
    let scheme = if Option.is_some tls then "https" else "http" in
    let host = Format.asprintf (if is_v4 ip then "%a" else "[%a]") Eio.Net.Ipaddr.pp ip in
    Printf.sprintf "%s://%s:%d" scheme host port

let announce config address = Logger.info "🦒 Kirin running on %s" (url config address)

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
  let sleep = Eio.Time.Mono.sleep (Eio.Stdenv.mono_clock env) in
  let counts = counts config in
  let leaving, leave = Eio.Promise.create () in
  let closed, close = Eio.Promise.create () in
  let serve () =
    while_open counts config @@ fun () ->
    with_certificate config ~env @@ fun () ->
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

let run ?(config = default_config) ?host ?port ?tls ?stop ?on_ready ~sw ~env handler =
  let config =
    {
      config with
      host = Option.value host ~default:config.host;
      port = Option.value port ~default:config.port;
      tls = (match tls with Some _ -> tls | None -> config.tls);
    }
  in
  check config;
  let on_ready = Option.value on_ready ~default:(announce config) in
  let run_until await_stop =
    exporting config ~env (fun () -> run_until await_stop ~config ~on_ready ~sw ~env handler)
  in
  (* A program may call this again and again. Its own switch would keep the threads of the
     log of each time. *)
  Eio.Switch.run ~name:"log" @@ fun log ->
  Logger.start log;
  match stop with
  | Some stop -> run_until (fun () -> Eio.Promise.await stop)
  | None ->
    let { notice; grace; cleanup; tracer; _ } = config in
    let for_spans = if Option.is_some tracer then Trace.time_at_the_end else 0. in
    let within = notice +. grace +. after_cancelling +. for_spans +. cleanup in
    let part = Stop_signals.register ~within ~cleanup () in
    Fun.protect ~finally:(fun () -> Stop_signals.unregister part) @@ fun () ->
    if Stop_signals.has_come () then
      Logger.warn "No server is started, because the program was asked to end"
    else run_until Stop_signals.await

let start ?config ?host ?port ?tls ?on_ready handler =
  Fun.protect ~finally:go_on @@ fun () ->
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw -> run ?config ?host ?port ?tls ?on_ready ~sw ~env handler
