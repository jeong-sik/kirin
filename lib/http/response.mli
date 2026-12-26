(** A response, and how it looks on an HTTP/1.1 connection.

    Content-Length, Transfer-Encoding and Connection tell the client where the
    response ends and whether another one follows. They have to match the bytes
    that are sent, so they are written here, from the body that is about to be
    sent, and never copied from the response: a length that a handler or a
    middleware set goes stale as soon as another one changes the body, and the
    client then waits for bytes that do not come. *)

(** What the function gets that produces a streamed body. *)
type streamed = {
  send : string -> unit;
      (** Sends the next bytes of the body, and returns when the operating
          system has taken them. *)
  stopping : unit Eio.Promise.t;
      (** Resolved when the server wants to stop. It waits until the function
          has returned: a body without an end has to end then. *)
  timers : Timers.t option;
      (** The ones of the server. [None] when no server sends the body, but a
          test reads it. *)
}

(** What the protocol gets that a connection was upgraded to. *)
type upgraded = {
  flow : Eio.Flow.two_way_ty Eio.Resource.t;
      (** The connection. It starts with the first byte that the client sent
          after its request. *)
  stopping : unit Eio.Promise.t;
      (** Resolved when the server wants to stop. It waits until the protocol
          has ended. *)
  input : Input.t;
      (** [flow] again, for a protocol that reads whole messages: they can be
          taken from the buffer. *)
  output : Output.t;
      (** [flow] again, for a protocol that sends whole messages: they do not
          mix when several fibers send. *)
  timers : Timers.t;  (** The ones of the server, to share its fiber. *)
  limits : Limits.t;
}

type body =
  | String of string
  | Stream of { length : int option; write : streamed -> unit }
  | Upgrade of (upgraded -> unit)
      (** For a 101: what goes on with the connection after the head. When the
          function returns, the connection closes as it does after a last
          response: the server ends its side, and reads for
          {!Limits.t.close} seconds what the client still sends. *)

type t = { status : Http.Status.t; headers : Http.Header.t; body : body }

(** How the client finds the end of the response. *)
type framing =
  | No_content
      (** The head is the whole response: an answer to HEAD, or a 101, 204 or
          304 status (RFC 9110 §6.4.1). *)
  | Sized of int  (** [Content-Length] *)
  | Chunked  (** [Transfer-Encoding: chunked] *)
  | Until_close
      (** The end of the connection is the end of the body: a streamed body of
          unknown length for an HTTP/1.0 client, which may not be sent chunks
          (RFC 9112 §6.1). *)

val framing : meth:Http.Method.t -> version:Head.version -> t -> framing

(** [asks_to_close t] is [true] when the handler set [Connection: close]. *)
val asks_to_close : t -> bool

(** [problem t] says why [t] cannot be sent: a header field that is no field,
    such as one with a line break, which would let its value go on as another
    header; a status that is not the last word on a request; a 101 without
    {!Upgrade}, or the other way round. *)
val problem : t -> string option

(** [head ~meth ~version ~closes ~date framing t] is the status line and the
    header fields of [t], up to the empty line. [closes] says that the server
    ends the connection after this response. [date] is for the Date field,
    unless [t] has one. *)
val head :
  meth:Http.Method.t ->
  version:Head.version ->
  closes:bool ->
  date:string ->
  framing ->
  t ->
  string
