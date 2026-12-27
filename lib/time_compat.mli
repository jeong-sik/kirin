(** The time for code that has no clock at hand.

    [Kirin.start], [Kirin.run] and {!Server.serve} set the clock. A program
    without a server sets it itself:
    {[
      let () =
        Eio_main.run @@ fun env ->
        Time_compat.set_clock (Eio.Stdenv.clock env);
        send_all_reminders ()
    ]}

    There is one clock for the whole process. Every domain can use it. *)

val set_clock : float Eio.Time.clock_ty Eio.Resource.t -> unit
val clear_clock : unit -> unit
val has_clock : unit -> bool

(** [restoring_clock fn] is [fn ()]. When it is over, the clock is the one that was there
    before, or none, whatever has been set meanwhile. *)
val restoring_clock : (unit -> 'a) -> 'a

(** Seconds since 1970, by the clock or, when none is set, by
    [Unix.gettimeofday]. *)
val now : unit -> float

(** {!now} in whole milliseconds. *)
val now_ms : unit -> int

(** {!now} in whole microseconds. *)
val now_us : unit -> Int64.t

(** [sleep seconds] suspends the fiber, also when no clock is set. Outside of the
    event loop of Eio there is no fiber, and [Unix.sleepf] is what waits there. *)
val sleep : float -> unit

(** [timed fn] is the result of [fn ()] and the seconds that it took. *)
val timed : (unit -> 'a) -> 'a * float

(** The same in whole milliseconds. *)
val timed_ms : (unit -> 'a) -> 'a * int
