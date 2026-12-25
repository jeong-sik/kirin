(** The bytes that have arrived on a connection and are not used yet.

    It differs from [Eio.Buf_read] in one point: a read can outlive the fiber
    that waits for it. A server listens for the end of the connection while a
    handler runs; when the handler is done, nobody waits for that read any
    more, and it becomes the first read of the next request. With TLS every
    read has to be like that: cancelling one inside a record makes the
    connection unusable.

    Several fibers may wait at the same time; they share one read. *)

type t

(** [create ~max_size source] reads from [source] and holds at most [max_size]
    bytes. The buffer starts with [initial_size] bytes (default: 4 KiB) and
    grows while reads fill it. It goes back to that size when everything was
    consumed and less than that arrives at a time.

    With [~reads_in:sw] each read runs in a fiber of [sw] and goes on when the
    fiber that asked for it is cancelled. Without it, only the reads of
    {!read_ahead} do; that saves a fiber for each read of a socket, where
    cancelling is harmless. *)
val create : ?initial_size:int -> ?reads_in:Eio.Switch.t -> max_size:int -> _ Eio.Flow.source -> t

(** What has arrived. The view is valid until the next call of {!ensure} or
    {!read_ahead}. *)
val peek : t -> Cstruct.t

(** The number of bytes in {!peek}. *)
val length : t -> int

val max_size : t -> int

(** [allow t size] raises {!max_size} to [size], unless it is that large
    already. *)
val allow : t -> int -> unit

(** The number of bytes that have arrived since the beginning, with the ones
    that were consumed. *)
val received : t -> int

(** [consume t n] drops the first [n] bytes. *)
val consume : t -> int -> unit

(** More bytes are wanted than {!max_size}. *)
exception Full

(** [ensure t n] waits until {!length} is at least [n].
    @raise End_of_file when the connection ends before that. One that was reset
    or timed out has ended.
    @raise Full if [n] is more than {!max_size}. *)
val ensure : t -> int -> unit

(** [read_ahead ~sw t] waits until something arrives that was not there
    before, whatever {!length} is. A read that it starts runs in a fiber of
    [sw] and goes on when the caller is cancelled. The result is [`End] when
    the connection has ended, and [`Full] when there is no room for more. *)
val read_ahead : sw:Eio.Switch.t -> t -> [ `More | `End | `Full ]
