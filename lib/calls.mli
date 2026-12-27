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

(** [run t fn] is [fn ()] in the domain of [t]. For a fiber of this domain it is no more than
    that. For one of another domain, [fn] gets a fiber of its own:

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

(** [apart t fn] is [run t fn], but nothing goes along, and in the domain of [t] too [fn] has
    a fiber of its own. That is for what outlives the caller: a fiber that [fn] starts keeps
    nothing of it. *)
val apart : t -> (unit -> 'a) -> 'a

(** {1 Without waiting}

    Whoever waits lets the other fibers of its domain in. These do not, and they do their work
    also for a fiber that is cancelled. *)

(** Why a function is cancelled that runs in one domain for another one. *)
type why =
  | Caller_cancelled  (** The one who waits for it there is cancelled. *)
  | Not_held  (** Nobody waits for it there. *)

(** What the function sees: [Eio.Cancel.Cancelled (Let_go why)]. *)
exception Let_go of why

(** @raise Invalid_argument in another domain than that of [t], and in a system thread. *)
val check_here : t -> unit

(** [send t fn] is [fn ()] in the domain of [t], a moment later. [fn] must neither wait nor
    raise. When [t] is gone, nobody calls it. *)
val send : t -> (unit -> unit) -> unit

(** [start ~sw t fn ~held_by hold] begins [fn] here and now, in a fiber of [sw], which is a
    switch of this domain and that of [t].

    [hold wait] is for the domain of [held_by], a moment later. It must not raise, and calls
    [wait] at once or never. [wait ()] returns when [fn] has ended, and all that it has sent to
    [held_by] has begun. What cancels [wait] cancels [fn]. If [hold] has not called it, [fn] is
    cancelled too: nobody there can wait for it any more.

    [fn] sees [Let_go Not_held] also when it is [held_by] that comes to its end. When [wait] is
    called in a function that is held itself, and that one is let go, the reason goes on to
    [fn].

    The result is that of [fn]. It is [None] when [fn] never begins, because [sw] or
    [held_by] is at its end.
    @raise Invalid_argument in another domain than that of [t], and in a system thread. *)
val start :
  sw:Eio.Switch.t ->
  t ->
  (unit -> 'a) ->
  held_by:t ->
  ((unit -> unit) -> unit) ->
  'a Eio.Promise.or_exn option

(** [stay t fn ~held_by hold] is [Some (fn ())], here and now and in this fiber. Meanwhile
    [hold wait] is for the domain of [held_by], as with {!start}. It is [None] when [fn] has
    failed after [wait] was cancelled.

    @raise Gone when [held_by] is at its end.
    @raise Invalid_argument in another domain than that of [t], and in a system thread. *)
val stay : t -> (unit -> 'a) -> held_by:t -> ((unit -> unit) -> unit) -> 'a option

(** [let_them_begin t] returns when all that others have sent to [t] so far has begun, or
    never will. *)
val let_them_begin : t -> unit
