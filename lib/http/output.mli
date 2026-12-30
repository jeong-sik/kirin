(** What a connection sends.

    The fiber that sends is the fiber that waits. There is no queue: {!send}
    returns when the operating system has taken the bytes, so whoever produces
    a response is as slow as its client, and learns of a failure at once. A
    sink that has a queue, as TLS does for one write, changes nothing: what it
    could not pass on in time has not been sent. *)

type t

(** Why nothing more can be sent. The bytes of a {!send} that failed may have
    left in part, and nothing can follow half a chunk. So the first failure is
    final. *)
type failure =
  | Stalled  (** The client did not make room for the next slice in time. *)
  | Lost of exn  (** The connection is broken. *)
  | Interrupted  (** A {!send} was cancelled. *)

exception Failed of failure

val pp_failure : Format.formatter -> failure -> unit

(** The size of one slice: 64 KiB. *)
val slice_size : int

(** Buffers for {!create}, up to this size. *)
val slices : unit -> Slices.t

(** [create ~timers ~slices ~limit sink]. The client has [limit] seconds to
    make room for each slice, or less when [timers] says so. What waits meanwhile
    counts in [load]. *)
val create :
  timers:Timers.t -> slices:Slices.t -> ?load:Load.t -> limit:float -> _ Eio.Flow.sink -> t

(** [send t pieces] sends the strings one after another, in slices. The pieces
    of one call stay together when several fibers send.
    @raise Failed as described there. The call that is cancelled raises
    [Cancelled], the later ones [Failed Interrupted]. *)
val send : t -> string list -> unit

(** [while_sent t texts fn] is [fn ()]. Meanwhile [texts] count as the pieces of a
    {!send} do: for a sender that has a way of its own to pass them on. See
    {!Load.while_sent}. *)
val while_sent : t -> string list -> (unit -> 'a) -> 'a

(** [while_kept t texts fn] is [fn ()]. Meanwhile [texts] count, because they are ready but
    have to wait for something else than the client. See {!Load.while_kept}. *)
val while_kept : t -> string list -> (unit -> 'a) -> 'a

(** [send_slice t ~room fill] lends a buffer to [fill], and sends the first bytes of it, as
    many as [fill] says. The buffer has [room] bytes at least, but not more than
    {!slice_size}. It fails as {!send} does. *)
val send_slice : t -> room:int -> (Cstruct.t -> int) -> unit

(** [write t buffers] writes some bytes of [buffers], as
    {!Eio.Flow.single_write} does, with the time limit of {!send}. When it is
    cancelled it has written nothing, and that is no failure. *)
val write : t -> Cstruct.t list -> int

val failure : t -> failure option

(** How many bytes the operating system has taken since the beginning, also those of
    a call that failed. With TLS, a write that failed counts in full. *)
val sent : t -> int
