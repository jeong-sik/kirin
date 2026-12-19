(** Kirin Graceful Shutdown Module

    Provides graceful shutdown capabilities for production deployments.
    Handles SIGTERM/SIGINT signals and drains active connections.

    {b Features:}
    - Signal handling (SIGTERM, SIGINT)
    - Connection draining with timeout
    - Shutdown hooks for cleanup
    - Health check integration

    {b Example:}
    {[
      Eio_main.run @@ fun env ->
      Time_compat.set_clock (Eio.Stdenv.clock env);
      Eio.Switch.run @@ fun sw ->
      let shutdown = Shutdown.create ~timeout:30.0 () in

      (* Register cleanup hooks *)
      Shutdown.on_shutdown shutdown (fun () ->
        Printf.printf "Closing database connections...\n";
        Db.close_all ());

      (* Serve until SIGTERM/SIGINT, then drain and run the hooks.
         [Kirin.run] serves inside this Eio loop; [Kirin.start] starts
         its own loop and cannot be used here. *)
      Shutdown.run shutdown (fun () ->
        Kirin.run ~sw ~env (Shutdown.middleware shutdown routes))
    ]}
*)

(** {1 Types} *)

(** Shutdown state *)
type state =
  | Running
  | ShuttingDown
  | Stopped

(** Shutdown configuration *)
type config = {
  timeout : float;           (** Max seconds to wait for connections to drain *)
  force_after : float;       (** Force shutdown after this many seconds *)
}

(** Shutdown hook *)
type hook = unit -> unit

(** Raised by {!initiate} when connections are still active and no Eio
    clock is set to measure the drain [timeout]. *)
exception Clock_not_set

(** Shutdown manager *)
type t = {
  config : config;
  mutable state : state;
  mutable hooks : hook list;
  mutable active_connections : int;
  mutex : Eio.Mutex.t;
  condition : Eio.Condition.t;
      (** Broadcast when [active_connections] drops to 0 and when [state]
          becomes [Stopped]. *)
  signalled : bool Atomic.t;
      (** Set by the SIGTERM/SIGINT handler. *)
  signal_received : Eio.Condition.t;
      (** Broadcast by the SIGTERM/SIGINT handler. *)
}

(** {1 Helpers} *)

(** Run [f] with the mutex locked.

    Every [f] passed here only reads and writes manager fields and cannot
    raise.  The lock is taken inside [Eio.Cancel.protect] because
    [use_rw ~protect] still lets the wait for the lock be cancelled: a
    cancelled request handler would then skip [connection_end] in
    {!track_connection}, leaving [active_connections] too high for good,
    and [Fun.protect] would turn the [Cancelled] into
    [Fun.Finally_raised]. *)
let with_lock t f =
  Eio.Cancel.protect (fun () -> Eio.Mutex.use_rw ~protect:false t.mutex f)

(** {1 Creation} *)

(** Default configuration *)
let default_config = {
  timeout = 30.0;
  force_after = 60.0;
}

(** Create a shutdown manager *)
let create ?(timeout = 30.0) ?(force_after = 60.0) () = {
  config = { timeout; force_after };
  state = Running;
  hooks = [];
  active_connections = 0;
  mutex = Eio.Mutex.create ();
  condition = Eio.Condition.create ();
  signalled = Atomic.make false;
  signal_received = Eio.Condition.create ();
}

(** {1 State Management} *)

(** Get current state *)
let state t = with_lock t (fun () -> t.state)

(** Check if running *)
let is_running t = state t = Running

(** Check if shutting down *)
let is_shutting_down t = state t = ShuttingDown

(** Check if stopped *)
let is_stopped t = state t = Stopped

(** {1 Connection Tracking} *)

(** Increment active connection count *)
let connection_start t =
  with_lock t (fun () ->
    if t.state = Running then begin
      t.active_connections <- t.active_connections + 1;
      true
    end else
      false  (* Reject new connections during shutdown *)
  )

(** Decrement active connection count *)
let connection_end t =
  with_lock t (fun () ->
    t.active_connections <- max 0 (t.active_connections - 1);
    if t.active_connections = 0 then
      Eio.Condition.broadcast t.condition
  )

(** Get active connection count *)
let active_connections t =
  with_lock t (fun () -> t.active_connections)

(** Wrap a handler to track connections *)
let track_connection t handler req =
  if connection_start t then begin
    Fun.protect
      ~finally:(fun () -> connection_end t)
      (fun () -> handler req)
  end else
    (* Server is shutting down, reject request *)
    match state t with
    | Running -> 
      (* Should not happen if connection_start returned false, but handle anyway *)
      Response.make ~status:`Service_unavailable (`String "Server is shutting down")
    | ShuttingDown | Stopped ->
      Response.make ~status:`Service_unavailable (`String "Server is shutting down")

(** {1 Hooks} *)

(** Register a shutdown hook *)
let on_shutdown t hook =
  with_lock t (fun () ->
    t.hooks <- hook :: t.hooks
  )

(** Run all shutdown hooks *)
let run_hooks t =
  let hooks = with_lock t (fun () -> t.hooks) in
  List.iter (fun hook ->
    try hook ()
    with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | exn ->
      Logger.warn "Shutdown hook error: %s" (Printexc.to_string exn)
  ) hooks

(** {1 Shutdown Process} *)

(** [Time_compat.sleep] without a clock does not suspend the fiber: it
    either blocks the whole domain in [Unix.sleepf] (mcp_protocol 1.2.0),
    so no fiber can reach [connection_end], or raises [Failure] (later
    versions).  The drain checks for a clock before it waits. *)
let require_clock () =
  if not (Time_compat.has_clock ()) then raise Clock_not_set

(** Wait for active connections to drain, for at most [config.timeout]
    seconds on the [Time_compat] clock.  Returns whether they drained.

    The wait is [Eio.Time.with_timeout] spelled out with [Time_compat.sleep],
    because the global clock is only reachable through [Time_compat].  The
    drained check and [await] share one lock, so a [connection_end] in
    between is not missed; [use_ro] unlocks rather than poisons the mutex
    when the wait is cancelled. *)
let wait_for_drain t =
  let drained () = t.active_connections = 0 in
  let await_drained () =
    Eio.Mutex.use_ro t.mutex (fun () ->
      while not (drained ()) do
        Eio.Condition.await t.condition t.mutex
      done)
  in
  if not (Eio.Mutex.use_ro t.mutex drained) then begin
    require_clock ();
    Eio.Fiber.first
      (fun () -> Time_compat.sleep t.config.timeout)
      await_drained
  end;
  Eio.Mutex.use_ro t.mutex drained

(** Initiate graceful shutdown

    Raises [Clock_not_set], and leaves the state [Running], when
    connections are active but no clock is set to time their drain.  The
    check runs under the same lock as the state change: once the state is
    [ShuttingDown], [connection_start] refuses new connections, so a drain
    that needed no clock at that moment never needs one. *)
let initiate t =
  let start = with_lock t (fun () ->
    match t.state with
    | Running when t.active_connections > 0 && not (Time_compat.has_clock ()) ->
      `Needs_clock
    | Running ->
      t.state <- ShuttingDown;
      `Started
    | ShuttingDown | Stopped -> `Already_started
  ) in

  match start with
  | `Needs_clock -> raise Clock_not_set
  | `Already_started -> ()
  | `Started -> begin
    Printf.printf "\n🛑 Initiating graceful shutdown...\n%!";

    (* Wait for active connections to drain *)
    let drained = wait_for_drain t in
    if drained then
      Printf.printf "✅ All connections drained\n%!"
    else
      Printf.printf "⚠️  Timeout waiting for connections (forcing shutdown)\n%!";

    (* Run cleanup hooks *)
    Printf.printf "🧹 Running cleanup hooks...\n%!";
    run_hooks t;

    (* Mark as stopped *)
    with_lock t (fun () ->
      t.state <- Stopped;
      Eio.Condition.broadcast t.condition);
    Printf.printf "👋 Shutdown complete\n%!"
  end

(** Wait until [state] is [Stopped], whoever ran the shutdown sequence. *)
let await_stopped t =
  let stopped () =
    match t.state with
    | Stopped -> true
    | Running | ShuttingDown -> false
  in
  Eio.Mutex.use_ro t.mutex (fun () ->
    while not (stopped ()) do
      Eio.Condition.await t.condition t.mutex
    done)

(** Run the shutdown sequence, or wait for the one already running.
    [initiate] returns at once when another fiber has started it, so
    without the wait a caller could go on while hooks are still running. *)
let shutdown_and_wait t =
  initiate t;
  await_stopped t

(** {1 Signal Handling} *)

(** Setup signal handlers

    The handler only records the signal: it sets an atomic flag and calls
    [Eio.Condition.broadcast], the one Eio operation its README lists as
    safe in a signal handler.  OCaml runs a handler wherever the program
    is, often inside the Eio scheduler outside any fiber, where Eio
    effects such as taking a mutex are unhandled.  The shutdown itself
    runs in a fiber that waits for the signal; {!run} starts that fiber. *)
let setup_signals t =
  let handler _signum =
    Atomic.set t.signalled true;
    Eio.Condition.broadcast t.signal_received
  in
  Sys.set_signal Sys.sigterm (Sys.Signal_handle handler);
  Sys.set_signal Sys.sigint (Sys.Signal_handle handler);
  Printf.printf "📡 Signal handlers installed (SIGTERM, SIGINT)\n%!"

(** Wait until a handler from {!setup_signals} has run.  [loop_no_mutex]
    registers for the broadcast before it reads the flag, so a signal that
    lands between the two is not missed; one that came earlier has set the
    flag. *)
let await_signal t =
  Eio.Condition.loop_no_mutex t.signal_received (fun () ->
    if Atomic.get t.signalled then Some () else None)

(** {1 Server Integration} *)

(** Run with graceful shutdown support

    Must be called inside Eio.  Sets up signal handlers and runs
    [server_fn] next to a fiber that waits for SIGTERM/SIGINT.
    When a shutdown signal is received, it will:
    1. Stop accepting new connections (through {!middleware})
    2. Wait for active connections to drain, while [server_fn] keeps
       serving them
    3. Run cleanup hooks
    4. Cancel [server_fn] and return

    If [server_fn] raises, the error is logged and the same shutdown
    runs.  If it returns, [run] returns without shutting down, unless a
    shutdown has started: then [run] waits for it to finish, because
    returning would cancel it halfway.
*)
let run t server_fn =
  setup_signals t;
  Eio.Fiber.first
    (fun () ->
      await_signal t;
      shutdown_and_wait t)
    (fun () ->
      match server_fn () with
      | () ->
        begin match state t with
        | Running -> ()
        | ShuttingDown | Stopped -> await_stopped t
        end
      | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
      | exception exn ->
        Logger.error "Server error: %s" (Printexc.to_string exn);
        shutdown_and_wait t)

(** Middleware that tracks connections and handles shutdown *)
let middleware t handler req =
  track_connection t handler req

(** {1 Status} *)

(** Get shutdown status as JSON *)
let status_json t =
  let state_str = match state t with
    | Running -> "running"
    | ShuttingDown -> "shutting_down"
    | Stopped -> "stopped"
  in
  `Assoc [
    ("state", `String state_str);
    ("active_connections", `Int (active_connections t));
    ("hooks_count", `Int (List.length (with_lock t (fun () -> t.hooks))));
  ]
