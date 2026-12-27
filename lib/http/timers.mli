(** Time limits.

    Every wait for a client has an end. So there is a limit for each wait, and
    nearly all of them are taken back before they run out. One fiber looks at
    all of them every [tick] seconds; to start a limit and to take it back
    costs neither a fiber nor a timer of the scheduler. A limit ends up to one
    tick late, and never early. *)

type t

(** [create ~sw ~tick clock] is a group of limits. The fiber that looks at them
    runs in [sw], and only in the domain of [sw] can they be used: to begin a
    limit elsewhere raises [Invalid_argument].

    Each time that fiber asks [shrink_by ()] for a number of seconds. The limits that
    were made with [~shrinks:true] end so much earlier, as long as it stays like that.
    [infinity] remains no limit. *)
val create :
  sw:Eio.Switch.t -> tick:float -> ?shrink_by:(unit -> float) -> _ Eio.Time.Mono.t -> t

(** [beside ~sw t] is another group with the clock and the tick of [t], for the domain of
    [sw]. *)
val beside : sw:Eio.Switch.t -> t -> t

(** Seconds on the clock of the group. *)
val now : t -> float

(** [check_domain t] raises [Invalid_argument] in another domain than that of [t]. *)
val check_domain : t -> unit

(** A limit that has been started. *)
type limit

(** [within t seconds fn] is [Ok (fn limit)], or [Error `Timeout] when [fn] had
    not finished after [seconds] and was cancelled. [infinity] is no limit.

    What [fn] returns counts, even when its time has just run out. An
    exception from [fn] passes through, but not when the limit has ended:
    code that is cancelled may turn [Cancelled] into an exception of its
    own. *)
val within : ?shrinks:bool -> t -> float -> (limit -> 'a) -> ('a, [> `Timeout ]) result

(** [after t seconds fn] is a limit that calls [fn] when it ends. [fn] must not
    wait. *)
val after : ?shrinks:bool -> t -> float -> (unit -> unit) -> limit

(** These do nothing to a limit that has ended or was cancelled. *)

(** [set limit seconds] lets it end [seconds] from now.
    @raise Invalid_argument in another domain. *)
val set : limit -> float -> unit

(** [expire limit] ends it now. *)
val expire : limit -> unit

(** [cancel limit] takes it back: it never ends. *)
val cancel : limit -> unit

(** [paused limit fn] is [fn ()]. The time it takes does not count, unless
    {!set} was called meanwhile. When several fibers do this at the same time,
    [limit] goes on after the last of them. *)
val paused : limit -> (unit -> 'a) -> 'a

(** [inside limit fn] is {!within} for the time that [limit] has left. [limit]
    itself stands still meanwhile, as in {!paused}: whoever waits for [fn] can
    still do something about a timeout. When it stands still already, [fn] gets
    what it had left when that began. When it was cancelled, it does not stand
    still, and [fn] has the time until the moment at which it would have ended. *)
val inside : limit -> (limit -> 'a) -> ('a, [> `Timeout ]) result
