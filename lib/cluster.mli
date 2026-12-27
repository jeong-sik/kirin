(** Several processes that serve the same port.

    {[
      let () =
        Kirin.Cluster.start ~workers:4 (fun () ->
          let config = { Kirin.default_config with reuse_port = true } in
          Kirin.start ~config ~port:8000 routes)
    ]}

    Each worker has a heap of its own: a crash or a long garbage collection in one
    does not touch the others, and nothing is shared, so what is in the memory of
    one worker is not in another. That goes for its {{!Metrics.server}metrics} too. For more
    cores in one process there is {!Server.config}. [domains].

    The operating system shares the connections out. Linux does that evenly. macOS
    gives all of them to one process.

    OCaml cannot fork a program that has ever had a second domain, so {!start} has
    to come before anything that makes one, such as [Kirin_db.connect] to PostgreSQL:
    connect in [entry_point]. Otherwise it raises [Failure].

    Nor should there have been a second thread, such as one of {!Logger.start}. Nothing raises
    then, but up to OCaml 5.6 a worker lacks what makes its own threads take turns
    ({{:https://github.com/ocaml/ocaml/issues/15255}ocaml#15255}): one that computes for long
    holds up all others in its domain.

    @since 1.0.0
    @status needs-work *)

(** Worker [worker] has ended [crashes] times in a row, each time sooner than
    [min_restart_interval] after its start. *)
exception Crash_loop of { worker : int; crashes : int }

(** 1 second. *)
val default_min_restart_interval : float

(** 10. *)
val default_max_consecutive_crashes : int

(** 15 seconds, more than {!Server.default_config} takes without a [tracer]. *)
val default_grace : float

(** [start entry_point] runs [entry_point] in [workers] processes, one for each
    core unless given, and starts a worker again that ends, whatever its reason.
    It returns when it was told to stop and all workers have ended.

    - SIGTERM and SIGINT stop it: every worker gets SIGTERM, and SIGKILL if it is
      still there after [grace] seconds or when a second SIGINT comes. A worker needs
      the [notice], [grace] and [cleanup] of its {!Server.config} together, a second more
      for what cannot be cancelled, and two more for the last spans of a [tracer].
    - When another signal ends this process, such as SIGKILL or SIGHUP, the workers
      go on without it.
    - A worker that ended sooner than [min_restart_interval] seconds after its
      start has to wait for the rest of that time. After [max_consecutive_crashes]
      such ends in a row the cluster stops the other workers and raises
      {!Crash_loop}.
    - A worker that returns has the status 0, and one that raises 1.
    - None of this waits for whoever reads the {!Logger}'s lines.

    @raise Invalid_argument if [workers < 0], [max_consecutive_crashes < 1],
      [min_restart_interval] is not finite and positive, or [grace] is negative. *)
val start :
  ?workers:int ->
  ?min_restart_interval:float ->
  ?max_consecutive_crashes:int ->
  ?grace:float ->
  (unit -> unit) ->
  unit

(** {1 The decisions of {!start}} *)

(** How long to wait before a worker that was started at [last_spawn] and has
    ended is started again. Zero or less is at once. A clock that was moved back
    in between counts as no time at all. *)
val compute_backoff_delay :
  last_spawn:float -> now:float -> min_restart_interval:float -> float

val should_give_up : recent_crashes:int -> max_consecutive_crashes:int -> bool

(** The number of quick ends in a row, with the one [now]: 0 after an end that was
    not quick. *)
val next_recent_crashes :
  last_spawn:float ->
  now:float ->
  min_restart_interval:float ->
  recent_crashes:int ->
  int
