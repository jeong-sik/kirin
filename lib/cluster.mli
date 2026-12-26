(** Kirin Cluster - Multi-process Scale Up (PM2 style)

    Enables scaling across multiple CPU cores using operating system processes.
    Uses SO_REUSEPORT to allow multiple processes to bind to the same port.

    {b Benefits:}
    - Resilience: If one worker crashes, others keep running.
    - Isolation: Independent GC heaps per worker.
    - Performance: True parallelism without GC pauses affecting peers.

    @since 1.0.0
    @status needs-work
    Functional but lacks configuration options and signal handling refinements. *)

(** {1 Types} *)

(** Worker process info. *)
type worker = {
  pid : int;
  id : int;
}

(** Cluster state. *)
type t = {
  workers : (int, worker) Hashtbl.t;
  master_pid : int;
}

(** {1 Internal} *)

(** [create_socket port] creates a socket with SO_REUSEADDR. *)
val create_socket : int -> Unix.file_descr

(** [spawn_worker id entry_point] forks a worker process and returns it in
    the parent. In the child it never returns: the child runs
    [entry_point] and exits with status 0 when it returns, or 1 when it
    raises (including [Eio.Cancel.Cancelled]). *)
val spawn_worker : int -> (unit -> unit) -> worker

(** {1 Cluster Operations} *)

(** Raised by {!start} when worker slot [worker] has crashed [crashes]
    times in a row, each faster than [min_restart_interval]. *)
exception Crash_loop of { worker : int; crashes : int }

(** Minimum spacing between two spawns of the same worker id (default
    1.0s).  Used as the [min_restart_interval] default for [start]. *)
val default_min_restart_interval : float

(** Hard cap on consecutive fast crashes for a single worker id
    before the supervisor gives up (default 10).  Used as the
    [max_consecutive_crashes] default for [start]. *)
val default_max_consecutive_crashes : int

(** [compute_backoff_delay ~last_spawn ~now ~min_restart_interval]
    returns how long the supervisor should sleep before respawning.
    Returns [<= 0.0] when the worker has been alive at least
    [min_restart_interval] (spawn immediately). If [now] is before
    [last_spawn] (the wall clock moved back), the elapsed time counts as
    zero, so the delay never exceeds [min_restart_interval]. *)
val compute_backoff_delay :
  last_spawn:float -> now:float -> min_restart_interval:float -> float

(** [should_give_up ~recent_crashes ~max_consecutive_crashes] returns
    [true] once a slot has crashed faster than [min_restart_interval]
    that many times in a row.  {!start} then stops the other workers and
    raises {!Crash_loop} rather than continue fork-bombing the host. *)
val should_give_up :
  recent_crashes:int -> max_consecutive_crashes:int -> bool

(** [next_recent_crashes ~last_spawn ~now ~min_restart_interval
    ~recent_crashes] returns the updated fast-crash counter after a
    crash.  A crash that took longer than [min_restart_interval]
    resets the counter to [1]; a faster crash increments. A negative
    elapsed time counts as zero, i.e. as a fast crash. *)
val next_recent_crashes :
  last_spawn:float ->
  now:float ->
  min_restart_interval:float ->
  recent_crashes:int ->
  int

(** [start ?workers ?min_restart_interval ?max_consecutive_crashes
    entry_point] starts the cluster.

    Forks [workers] child processes, each running [entry_point].
    The master process supervises and respawns crashed workers,
    inserting a sleep when the same slot crashes within
    [min_restart_interval] seconds and giving up after
    [max_consecutive_crashes] consecutive fast crashes — without
    these guards a worker that reliably raises on startup (port
    already bound, config invalid) would let the supervisor
    fork-bomb the host.

    A [fork] that fails with [EAGAIN] or [ENOMEM] keeps the slot: the
    supervisor waits [min_restart_interval] and tries again.

    [start] does not return normally. Before any exception leaves it, it
    sends SIGTERM to every worker it still tracks and waits for each to
    exit, so no worker keeps the port bound; the caller's deployment
    supervisor (systemd, k8s) decides what to do next.

    @param workers Number of worker processes (default 0: CPU count)
    @param min_restart_interval Minimum gap before respawn (default 1.0s)
    @param max_consecutive_crashes Cap on fast-crash loop (default 10)
    @raise Crash_loop when a slot exceeds [max_consecutive_crashes]
    @raise Failure if this process has started a domain, as {!Db.connect} does
    for PostgreSQL: OCaml cannot fork it then
    @raise Unix.Unix_error with [ECHILD] when no child is left to wait for,
    for example because SIGCHLD is ignored and children are reaped
    automatically
    @raise Invalid_argument if [workers < 0], [min_restart_interval] is not
    finite and positive, or [max_consecutive_crashes < 1]; nothing is
    forked then *)
val start :
  ?workers:int ->
  ?min_restart_interval:float ->
  ?max_consecutive_crashes:int ->
  (unit -> unit) ->
  unit
