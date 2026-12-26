(** The streams of a connection with HTTP/2, one for each request (RFC 9113 §5).

    A stream begins with the header fields of a request, and gets a fiber that answers it.
    It ends with a whole response, or when one side gives it up. Which frames may come, and
    in what order, is a matter of {!Http2}. *)

type t

(** [create transport outbox ~requests] is for a new connection. The fibers of its requests
    run in [requests]. The client has {!Limits.t.head} seconds until {!ready}. *)
val create : Transport.t -> Outbox.t -> requests:Eio.Switch.t -> t

(** [ready t] says that the client has begun as it should, and may send requests. *)
val ready : t -> unit

(** Resolved when nobody needs the connection any more: no stream was open for
    {!Limits.t.idle} seconds, or none is and the server stops. *)
val unused : t -> unit Eio.Promise.t

(** [stop t] is for a server that stops, see {!Connection.finish}. *)
val stop : t -> unit

(** {1 One stream} *)

type stream

val inbox : stream -> Inbox.t
val out : stream -> Outbox.stream

(** What the number of a stream says. *)
type state =
  | Idle  (** The client has not opened it. *)
  | Open of stream  (** Without a whole response. *)
  | Ended_here
      (** This side has ended it, and the client may not have known that when it sent
          what comes now. It has to be ignored (§5.1). *)
  | Closed

val state : t -> int -> state

(** Whether a client opens streams with this number. The even ones are for a server that
    pushes. *)
val is_from_client : int -> bool

(** [serve t id fields ~ends_stream ~start] opens stream [id], and answers the request with
    these fields in a fiber. [None] are more fields than {!Limits.t.head_size} lets. With
    [ends_stream] the request has no body. It has arrived at [start].

    When there are too many streams already, the client learns that nothing was done for this
    one. *)
val serve :
  t ->
  int ->
  Hpack.field list option ->
  ends_stream:bool ->
  start:float ->
  (unit, Frame.error) result

(** {1 What a client does wrong}

    Each [Error] is one that the connection does not survive. *)

(** What the writer of a response gets that has not left it alone. *)
exception Rules_broken of Frame.error

(** [charge t] counts something that costs a client a few bytes and is work for this side. A
    client may do a thousand such things at once, or two for each of {!Limits.t.streams} if
    that is more, because a browser gives up all of its streams when somebody leaves the
    page. Then it may do a hundred in each second. *)
val charge : t -> (unit, Frame.error) result

(** [given_up t stream code] is for a client that has reset [stream]. *)
val given_up : t -> stream -> Frame.code -> (unit, Frame.error) result

(** [fail t id error] ends stream [id] because of an error in one of its frames, which does
    not matter to the others. *)
val fail : t -> int -> Frame.error -> (unit, Frame.error) result

(** {1 The end of the connection} *)

(** [go_away t ~why code] says that it ends now, and which stream was the last one that this
    side has looked at. The client can send the requests after that one again. *)
val go_away : t -> why:string -> Frame.code -> unit

(** [abandon_all t why] ends the work on all requests. *)
val abandon_all : t -> exn -> unit
