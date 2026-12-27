(** Accepting connections. *)

type event =
  | Opened  (** A connection was accepted. *)
  | Closed  (** One of those is closed. *)
  | Full of int
      (** So many connections are open. New clients wait. This comes once, until
          a new client has found a free place again. *)
  | Cannot_accept of exn
      (** The process has no descriptor or no memory left for a connection. The
          listener tries again after {!pause} seconds. *)
  | Not_opened of exn
      (** A connection failed before it was accepted: its client has left already, or
          the network is in the way. *)
  | Not_secured of Eio.Net.Sockaddr.stream * Secure.failure
      (** This client and the server did not agree on TLS. *)
  | Failed of exn * Printexc.raw_backtrace
      (** A connection ended with an exception that is no fault of its client:
          a defect. The others go on. *)

val pp_event : Format.formatter -> event -> unit

(** 1. *)
val pause : float

(** The error of the operating system that is behind an exception of Eio about
    sockets. *)
val unix_error : exn -> Unix.error option

(** A limit for the number of open connections. The listeners of several
    domains can share one. *)
type slots

val slots : int -> slots

(** How many connections are open now. *)
val open_connections : slots -> int

(** [run ~stop ~slots ~on_event ~mono_clock share socket] accepts connections
    on [socket], and serves each in a fiber of its own, until [stop] is
    resolved. It returns when the last one has ended: the ones without a
    request end at once, and the others with their response. To give them only
    so much time, cancel [run]. [socket] may be closed as soon as [stop] is
    resolved.

    [share sw] is called once, for the connections of this listener; see
    {!Connection.share}.
    @raise Eio.Io when [socket] cannot be used any more, such as one that was
    closed. *)
val run :
  stop:unit Eio.Promise.t ->
  slots:slots ->
  on_event:(event -> unit) ->
  mono_clock:_ Eio.Time.Mono.t ->
  (Eio.Switch.t -> Connection.shared) ->
  _ Eio.Net.listening_socket ->
  unit
