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

let now () = Time_compat.now ()

let with_lock t f =
  Eio.Mutex.use_rw ~protect:true t.mutex f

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

(* Poll-based drain that *actually* honours [config.timeout].

   The previous implementation called [Eio.Condition.await] inside
   a [now () < deadline] while-loop.  [await] has no timeout
   parameter — it only returns when [connection_end] broadcasts.
   If every active connection is stuck (slow client, deadlocked
   handler, dropped socket without RST), [connection_end] is never
   called, no broadcast arrives, and [await] waits forever.  The
   [now () < deadline] guard is never re-evaluated, so the
   configured timeout is silently dead: K8s has to send SIGKILL
   after [terminationGracePeriodSeconds] to actually stop the
   process and the graceful-drain contract is broken.

   Switch to a short [Time_compat.sleep] poll loop so the deadline
   is observed independent of any broadcast.  Polling is wasteful
   in steady state, but [wait_for_drain] only runs once per
   process lifetime, and 50ms is fine-grained enough that the
   typical drain finishes in one or two cycles. *)
let wait_for_drain_poll_interval = 0.05

let wait_for_drain t =
  let deadline = now () +. t.config.timeout in
  let drained = ref false in
  let timed_out = ref false in
  while not !drained && not !timed_out do
    let count = with_lock t (fun () -> t.active_connections) in
    if count = 0 then drained := true
    else if now () >= deadline then timed_out := true
    else begin
      let remaining = deadline -. now () in
      let s = min wait_for_drain_poll_interval (max 0.0 remaining) in
      if s > 0.0 then Time_compat.sleep s
      else timed_out := true
    end
  done;
  !drained

(** Initiate graceful shutdown *)
let initiate t =
  let should_shutdown = with_lock t (fun () ->
    if t.state = Running then begin
      t.state <- ShuttingDown;
      true
    end else
      false
  ) in

  if should_shutdown then begin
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
    runs.  If it returns, [run] returns without shutting down.
*)
let run t server_fn =
  setup_signals t;
  Eio.Fiber.first
    (fun () ->
      await_signal t;
      shutdown_and_wait t)
    (fun () ->
      try
        server_fn ()
      with
      | Eio.Cancel.Cancelled _ as exn -> raise exn
      | exn ->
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
