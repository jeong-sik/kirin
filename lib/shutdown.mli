(** Graceful shutdown with signal handling and connection draining.

    @since 1.0.0
    @status stable *)

(** {1 Types} *)

type state = Running | ShuttingDown | Stopped
type config = { timeout : float; force_after : float; }
type hook = unit -> unit

(** Raised by {!initiate} (and so by {!run}) when connections are still
    active and no Eio clock is set to measure the drain [timeout].  It is
    raised before the state changes, so the state stays [Running]; only a
    clock cleared from another domain while the drain runs raises it later,
    from [ShuttingDown].  [Kirin.run] and [Kirin.start] set the clock when
    they start serving; other callers call
    [Time_compat.set_clock (Eio.Stdenv.clock env)] inside [Eio_main.run]
    before {!run}. *)
exception Clock_not_set

type t

(** {1 Configuration} *)

val default_config : config

(** {1 Creation} *)

val create : ?timeout:float -> ?force_after:float -> unit -> t

(** {1 State Management} *)

val state : t -> state
val is_running : t -> bool
val is_shutting_down : t -> bool
val is_stopped : t -> bool

(** {1 Connection Tracking} *)

val connection_start : t -> bool
val connection_end : t -> unit
val active_connections : t -> int

(** {1 Hooks} *)

val on_shutdown : t -> hook -> unit

(** {1 Shutdown Process} *)

(** [initiate t] stops accepting connections, waits up to [timeout] seconds
    on the {!Time_compat} clock for active ones to end (waking as soon as
    the last one does), runs the hooks and sets the state to [Stopped].
    It returns at once if a shutdown has already started.  Raises
    {!Clock_not_set} if it has connections to drain but no clock. *)
val initiate : t -> unit

(** [setup_signals t] installs SIGTERM and SIGINT handlers that only record
    the signal for {!run}, which reacts to it.  A program that calls
    [setup_signals] without {!run} no longer stops on those signals. *)
val setup_signals : t -> unit

(** {1 Server Integration} *)

(** [run t server_fn] must be called inside Eio.  It installs the signal
    handlers and runs [server_fn ()].  On SIGTERM or SIGINT it calls
    {!initiate} while [server_fn] keeps serving the connections being
    drained, then cancels [server_fn] and returns.  If [server_fn] raises,
    the error is logged and the same shutdown runs.  If [server_fn]
    returns after a shutdown has started, [run] waits for it to finish.
    [server_fn] runs in
    the caller's Eio loop, so it must not start its own: use [Kirin.run],
    not [Kirin.start]. *)
val run : t -> (unit -> unit) -> unit
val middleware : t -> ('a -> Response.t) -> 'a -> Response.t

(** {1 Status} *)

val status_json :
  t -> [> `Assoc of (string * [> `Int of int | `String of string ]) list ]
