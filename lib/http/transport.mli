(** What is below HTTP: the bytes of one connection, and what the connections of one domain
    share. Nothing here depends on the version of HTTP. *)

(** {1 What connections share} *)

type shared = private {
  for_request : peer:Eio.Net.Sockaddr.stream -> (Application.t -> unit) -> unit;
  limits : Limits.t;
  load : Load.t;
  timers : Timers.t;
  slices : Slices.t;
  unsent : Unsent.t;
  date : Date.clock;
  leaving : unit Eio.Promise.t;
  mutable is_finishing : bool;
  to_tell : (unit -> unit) Lwt_dllist.t;
}

(** See {!Connection.share}. *)
val share :
  sw:Eio.Switch.t ->
  limits:Limits.t ->
  load:Load.t ->
  leaving:unit Eio.Promise.t ->
  clock:_ Eio.Time.clock ->
  mono_clock:_ Eio.Time.Mono.t ->
  (peer:Eio.Net.Sockaddr.stream -> (Application.t -> unit) -> unit) ->
  shared

(** See {!Connection.finish}. *)
val finish : shared -> unit

(** Whether a connection has to end with what it does now. *)
val ends_soon : shared -> bool

(** [told_to_stop shared tell fn] is [fn ()]. When {!finish} is called meanwhile, or was
    called already, this calls [tell], which must not wait. *)
val told_to_stop : shared -> (unit -> unit) -> (unit -> 'a) -> 'a

(** {1 One connection} *)

type t = private {
  shared : shared;
  sw : Eio.Switch.t;  (** of the connection *)
  peer : Eio.Net.Sockaddr.stream;
  is_secure : bool;  (** With TLS. *)
  flow : Eio.Flow.two_way_ty Eio.Resource.t;  (** With TLS, what is said inside of it. *)
  input : Input.t;
  output : Output.t;
}

val create :
  shared ->
  sw:Eio.Switch.t ->
  peer:Eio.Net.Sockaddr.stream ->
  is_secure:bool ->
  _ Eio.Flow.two_way ->
  t

(** [await_first_byte t ~is_first] is [true] when the first byte of a request is there, and
    [false] when the connection is over. Nobody is told that a connection without a request
    has ended: it is no failure. *)
val await_first_byte : t -> is_first:bool -> bool

(** [shutdown t how] is [Eio.Flow.shutdown] with a limit of {!Limits.t.close} seconds. *)
val shutdown : t -> Eio.Flow.shutdown_command -> unit

(** [linger t] ends a connection on which the client may still be sending. Closing it now
    would make the operating system answer the next bytes with a reset, and the client would
    lose the response it has not read yet (RFC 9112 §9.6). *)
val linger : t -> unit
