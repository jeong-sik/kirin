(** The answer to one request, from the first byte of the request to the last one of the
    response.

    Whatever goes wrong, a client learns of it. Before the first byte of a response it gets
    another response, from [on_failure]. After that the response is cut, so that a body that
    is not complete does not look like one that is.

    Nothing here depends on the version of HTTP. How bytes are sent, and what becomes of the
    connection, is in functions that this gets. *)

type t

(** [run transport application ~head ~start ~sent ~failure fn] is [fn answer], and tells
    [application] at the end what has become of the request.

    [head] is [None] when the request could not be read. Its first byte came at [start], on
    the clock of {!Timers.now}. [sent ()] is the number of bytes that were sent for it, and
    [failure ()] says whether more can be sent. *)
val run :
  Transport.t ->
  Application.t ->
  head:Head.t option ->
  start:float ->
  sent:(unit -> int) ->
  failure:(unit -> Output.failure option) ->
  (t -> 'a) ->
  'a

(** {1 The client} *)

(** [for_client t fn] is [Some (fn sw)], with a switch for the fibers of the request. It is
    [None] when the client has left before that. *)
val for_client : t -> (Eio.Switch.t -> 'a) -> 'a option

(** [client_left sw] cancels what [sw] is for: nobody waits for it any more. *)
val client_left : Eio.Switch.t -> unit

(** {1 The request} *)

(** Whether the client waits for [100 Continue] before it sends the body, and has not got
    it. *)
val asks_for_go_ahead : t -> bool

(** [await_body t ~arrived ~go_ahead wait] is [wait ()], which waits for the next bytes of
    the request body. So far, [arrived] bytes of it have come. The time of the handler stands
    still meanwhile: it cannot help it that the client is slow. When {!asks_for_go_ahead},
    this calls [go_ahead ()] first.
    @raise Body.Failed with [Timed_out], when all these waits together have taken longer than
    {!Limits.t.body} and {!Limits.t.body_rate} let them. *)
val await_body : t -> arrived:int -> go_ahead:(unit -> unit) -> (unit -> unit) -> unit

(** [respond t ~sw ~body head] is the response of the handler. The handler is not called
    when the server had no room for the request, see {!Load.during_request}. *)
val respond :
  t ->
  sw:Eio.Switch.t ->
  body:Body.t ->
  Head.t ->
  (Response.t, Application.failure) result

(** {1 The response} *)

(** [begins t status] says that a part of a response with this status may have left from now
    on. *)
val begins : t -> Http.Status.t -> unit

(** [ends t] says that all of the response has left. {!deliver} says so too when [send] has
    returned: this is for a [send] that still has something to do for the connection, which is
    no part of the request and of its time. *)
val ends : t -> unit

(** [write_body t ~length ~await_turn write send] runs the writer of a streamed body, with
    [send] for its pieces. When [length] was announced, it raises for a body that is longer,
    before it sends too much, and for one that is shorter. *)
val write_body :
  t ->
  length:int option ->
  await_turn:(unit -> unit) ->
  (Response.streamed -> unit) ->
  (string -> unit) ->
  unit

(** [deliver t ~problem ~send ~cut outcome] answers with the first of these that can be sent:
    the response of the handler, the one that [on_failure] has for its failure, the status
    alone.

    [problem response] says why a response cannot be sent. [send response] sends one, and
    [cut body] ends one of which only a part was sent. Both say what becomes of the
    connection. When nothing at all could be sent, that is [cut] too. *)
val deliver :
  t ->
  problem:(Response.t -> string option) ->
  send:(Response.t -> 'next) ->
  cut:(Response.body -> 'next) ->
  (Response.t, Application.failure) result ->
  'next
