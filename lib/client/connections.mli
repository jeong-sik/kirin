(** The connections of a client. Each is lent to one request at a time, and stays open
    for the next one.

    A connection has a fiber in the domain of the client that opens it, looks after it
    while nobody uses it, and closes it. The functions below may be called in every
    domain. *)

type t

(** [create ~sw ~clock ~allow network] opens its connections in [sw]. *)
val create :
  sw:Eio.Switch.t ->
  clock:_ Eio.Time.Mono.t ->
  allow:(Eio.Net.Ipaddr.v4v6 -> bool) ->
  Network.t ->
  t

(** Resolved when the switch of [t] ends. It waits then for every connection that is
    lent, so whoever has one has to give it back. *)
val closing : t -> unit Eio.Promise.t

(** {1 A new connection} *)

(** What a connection is before TLS. *)
type socket

(** [connect t url] waits for a connection to the host of [url]. *)
val connect : t -> Url.t -> (socket, Error.reason) result

val transport : socket -> Transport.t

(** [abandon socket] closes it. *)
val abandon : socket -> unit

(** {1 A connection for requests} *)

type connection = private {
  socket : socket;
  url : Url.t;  (** Of the first request. The others go to the same origin. *)
  flow : Network.flow;  (** With TLS, if there is any. *)
  input : Kirin_http.Input.t;  (** What has arrived on [flow]. *)
  was_cut : unit -> bool;
      (** Once [flow] has ended: whether that was without a word from the server. *)
}

(** 64 KiB, for the head of a response. *)
val max_head_size : int

val connection : socket -> Url.t -> Network.flow -> was_cut:(unit -> bool) -> connection

(** [take t url] is an idle connection to the origin of [url], and the last one that was
    used if there are several. The server has not closed it, and nothing has arrived on it
    after the last response: this looks, and does not rely on what was read before. *)
val take : t -> Url.t -> connection option

(** What becomes of a connection after a request. *)
type fate =
  | Keep of float  (** The next request may use it within so many seconds. *)
  | Close  (** Say goodbye, and close it. *)
  | Cut
      (** Close it without a word. This is for a request that was not sent completely.
          Its last bytes may wait in the layer of TLS, and would leave before the
          goodbye. *)

(** [give_back t connection fate] is for a connection that {!take} or {!connection} has
    returned, once. It does not wait. *)
val give_back : t -> connection -> fate -> unit

(** The longest time that a connection stays open without a request: 30 seconds. *)
val longest_idle : float

(** How many idle connections there are to one origin, and in all: 8 and 64. The one
    that has been idle for longest gives way. *)

val most_idle_for_one_origin : int
val most_idle : int
