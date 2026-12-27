(** Functions that one domain calls in another one. {!Owner} is what an application sees of
    this. *)

(** Where somebody waits for calls. *)
type t

(** [here ~sw] is the domain that calls it. A fiber of [sw] waits for the calls, and ends
    with [sw]: it does not keep [sw] open.
    @raise Invalid_argument if [sw] belongs to another domain. *)
val here : sw:Eio.Switch.t -> t

(** [with_here fn] is [fn t]. Here [t] is the domain of the caller until [fn] has returned,
    also while [fn] is being cancelled. So a function that [fn] calls in another domain can
    call back until it has ended itself. *)
val with_here : (t -> 'a) -> 'a

(** Whether the caller is a fiber in the domain of [t]. A system thread is not. *)
val is_here : t -> bool

exception Gone

(** [run t fn] is [fn ()], in a fiber in the domain of [t]. For a fiber of this domain it is
    no more than that. For one of another domain:

    - What [fn] returns or raises comes back.
    - When the caller is cancelled, so is [fn], and [run] ends when it has ended. When it
      has not begun yet, it never does, and [run] raises [Cancelled] at once.
    - What is known about the request, the span and the values that are provided here are
      there in [fn] too.

    [t] begins all calls that wait at the same moment in one turn, and then its other
    fibers have theirs.

    @raise Gone when the switch of [t] has ended, or ends before [fn].
    @raise Effect.Unhandled in a system thread. [fn] is not called then. *)
val run : t -> (unit -> 'a) -> 'a

(** {1 Without waiting}

    Whoever waits lets the other fibers of its domain in. These two do not, and they do their
    work also for a fiber that is cancelled. *)

(** [send t fn] is [fn ()] in the domain of [t], a moment later. [fn] must neither wait nor
    raise. When [t] is gone, nobody calls it. *)
val send : t -> (unit -> unit) -> unit

(** [start ~sw t fn ~held_by hold] begins [fn] here and now, in a fiber of [sw], which is a
    switch of this domain and that of [t].

    [hold wait] is for the domain of [held_by]. It calls [wait] in a fiber of its own, at once
    or never. [wait ()] is the end of [fn], and what cancels it cancels [fn]. If [hold] has not
    called it, [fn] is cancelled too: nobody there can wait for it any more.

    The result is that of [fn], or [None] when [held_by] is gone. [fn] does not run then.

    @raise Invalid_argument in another domain than that of [t], and in a system thread. *)
val start :
  sw:Eio.Switch.t ->
  t ->
  (unit -> 'a) ->
  held_by:t ->
  ((unit -> 'a) -> unit) ->
  'a Eio.Promise.or_exn option
