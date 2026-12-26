(** Work that is done again and again while the program runs, such as asking another
    service for what is new, or deleting what is old.

    {[
      let schedule db =
        Kirin.Schedule.[
          every 600. ~name:"read the scores" ~time_limit:60. (fun () -> read_scores db);
          daily ~at:(3, 30) ~utc_offset:9. ~name:"delete old sessions" ~time_limit:300.
            (fun () -> Result.map_error Kirin.Db.error_to_string (delete_old_sessions db));
        ]

      let serve ~sw ~env db =
        Eio.Fiber.both
          (fun () -> Kirin.run ~sw ~env (routes db))
          (fun () -> Kirin.Schedule.run ~env (schedule db))
    ]}

    A schedule is in the memory of the program. What was not done because the program
    did not run is not made up for. When several processes have the same schedule, each
    of them does all of the work; docs/API.md shows how they leave it to one of them,
    with a table in PostgreSQL.

    @since 3.0.0
    @status stable *)

(** {1 Work} *)

(** A function, and when it runs.

    The function returns [Ok ()], or [Error] with the reason for the log. An exception
    is a failure as well.

    {b One at a time.} A function never runs again before its last run has ended. After
    [time_limit] seconds a run is cancelled, and that is a failure; [infinity] is no
    limit. When it goes on in spite of that, the next one still waits for its end.

    {b Failures.} After a failure the function runs again in a minute, or after its
    usual pause if that is shorter. With every further failure it waits twice as long,
    up to an hour. After a success all is as before. Each failure is an error in the
    log, with the number of failures in a row and the time until the next try. A
    function that need not run again so soon writes to the log itself, and returns
    [Ok ()]. *)
type work

(** [every pause ~name ~time_limit fn] runs [fn] again [pause] seconds after it has
    ended. The first run comes in the first minute, or in the first [pause] if that is
    shorter, at a random moment: so not everything begins at once.

    [name] is for the log.
    @raise Invalid_argument if [pause] is not a number above 0, or [time_limit] is not
    above 0. *)
val every :
  float -> name:string -> time_limit:float -> (unit -> (unit, string) result) -> work

(** [daily ~at:(hour, minute) ~utc_offset ~name ~time_limit fn] runs [fn] once a day, at
    that time in a place that is [utc_offset] hours ahead of UTC: [9.] is Seoul, and
    [-3.5] is Newfoundland. After a failure it also runs in between.

    The offset is the same all year. In a place where the clocks change for the summer,
    [fn] runs an hour off by those clocks for a part of the year. Which place changes
    them when is in the tz database, which comes with neither OCaml nor Eio.

    A time that comes while [fn] still runs is left out. The clock of the computer may
    be set in the meantime: that is noticed within a minute, and a time that comes twice
    because of it counts once.
    @raise Invalid_argument if there is no such time or offset, or [time_limit] is not
    above 0. *)
val daily :
  at:int * int ->
  utc_offset:float ->
  name:string ->
  time_limit:float ->
  (unit -> (unit, string) result) ->
  work

(** {1 Doing it} *)

(** [run ~env schedule] does the work until SIGTERM or SIGINT comes, like
    {!Server.run}. Then nothing begins any more, and what runs has [grace] seconds
    before it is cancelled (default: that of {!Server.default_config}). [run] returns
    when nothing is left. When the caller is cancelled, so is the work.

    Failures go to the log. While {!Server.run} is at work too, nothing waits for whoever
    reads that. A program without a server calls {!Logger.start} for the same.

    Each function has a fiber of its own, and all of them run in the domain of the
    caller. One that computes for long holds up everything else there. If the server is
    there too, give the schedule another domain:
    {[
      Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) (fun () ->
        Kirin.Schedule.run ~env schedule)
    ]}

    @param stop ends it instead of the signals. The server can have the same one. In the
    event loop of [Eio_mock] it has to be there, because nothing can wait for a signal in
    that one. *)
val run :
  ?stop:unit Eio.Promise.t ->
  ?grace:float ->
  env:< clock : _ Eio.Time.clock ; mono_clock : _ Eio.Time.Mono.t ; .. > ->
  work list ->
  unit
