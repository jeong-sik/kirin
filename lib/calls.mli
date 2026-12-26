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
    - When the caller is cancelled, so is [fn], and [run] returns when it has ended. When
      it has not begun yet, it never does, and [run] returns at once.
    - What is known about the request, the span and the values that are provided here are
      there in [fn] too.

    @raise Gone when the switch of [t] has ended, or ends before [fn].
    @raise Effect.Unhandled in a system thread. [fn] is not called then. *)
val run : t -> (unit -> 'a) -> 'a
