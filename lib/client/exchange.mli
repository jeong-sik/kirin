(** One request over one connection, and the response to it. *)

type 'a outcome =
  | Answered of 'a
  | Failed of Error.reason
  | Unanswered
      (** The connection has ended before the first byte of a response. When it had been
          idle before, the server may have closed it for that, in the moment when the
          request was on its way. *)

(** [run connection message ~timers ~limits use] sends [message], and is
    [Answered (use response)] when the head of the response has arrived.

    [Keep] is what becomes of the connection when the request was sent, the server is
    ready for another one, and the response was read to its end. When a part of it is
    left it counts as read if that has arrived already and has no more than 64 KiB: nobody
    waits for something that nobody wants. *)
val run :
  Connections.connection ->
  Message.t ->
  timers:Kirin_http.Timers.t ->
  limits:Limits.t ->
  (Body.t Response.t -> 'a) ->
  'a outcome * Connections.fate
