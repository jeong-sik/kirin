(** One connection: one request after another, each with its response.

    {v
      first byte          head complete        handler returned      body sent
idle -----------> reading -------------> running -------------> writing -------> idle
    v}

    Whatever goes wrong, a client learns of it. Before the first byte of a
    response it gets another response, from [on_failure]. After that the
    connection is cut, so that a body that is not complete does not look like
    one that is. *)

(** The time that a handler has for its response. *)
type time = {
  set : float -> unit;
      (** [set seconds] is that many seconds from now, instead of what
          {!Limits.t.handler} has left. *)
  inside : 'a. (time -> 'a) -> ('a, [ `Timeout ]) result;
      (** [inside fn] gives [fn] the time that is left, and cancels it when that
          is over. [fn] uses the [time] it gets. Around [fn] the time stands still
          meanwhile, so there is some left for the answer to a [`Timeout]. *)
}

(** No end, for a request that did not come over a connection. *)
val no_limit : time

type request = {
  head : Head.t;
  target : Target.t;
  body : Body.t;
  peer : Eio.Net.Sockaddr.stream;
  time : time;
  fork : 'a. (unit -> 'a) -> 'a Eio.Promise.or_exn;
      (** [fork fn] runs [fn] in a fiber that goes on when the handler has
          returned: the writer of a streamed body can wait for its result. It is
          cancelled when the response has been sent, and when the client leaves.
          What it raises is in the promise, and nowhere else. *)
  timers : Timers.t option;
      (** The ones of the server. [None] when no server has read the request,
          but a test has made it. *)
}

(** Why a request gets no response from its handler. *)
type failure =
  | Bad_head of Head.error
  | Bad_framing of Framing.error
  | Slow_head  (** The head did not arrive in time. *)
  | Bad_body of Body.error
      (** The handler let {!Body.Failed} through, or the writer of a streamed
          response before it sent something. *)
  | Slow_handler
  | Raised of exn * Printexc.raw_backtrace  (** Any other exception of these. *)
  | Bad_response of string  (** See {!Response.problem}. *)

val pp_failure : Format.formatter -> failure -> unit
val failure_status : failure -> Http.Status.t

(** What the client cannot be told. *)
type trouble =
  | Not_taken of Output.failure  (** The client did not take the whole response. *)
  | Writer_failed of failure
      (** After its first bytes. The connection was cut. *)
  | Upgraded_failed of failure  (** The function of {!Response.Upgrade} raised. *)
  | No_failure_response of failure
      (** [on_failure] raised, or its response cannot be sent. The client got the
          status alone. *)

val pp_trouble : Format.formatter -> trouble -> unit

(** What an application does. [respond] and the functions of a response run in
    the fiber of the connection. They are cancelled when the client closes the
    connection, which is noticed within about a second. A client that closes
    only its sending side has closed it. *)
type application = {
  respond : request -> Response.t;
  on_failure : Head.t option -> failure -> Response.t;
      (** The response to send instead. There is no head when the request could
          not be read. *)
  report : Head.t option -> trouble -> unit;
}

(** What the connections of one domain share. *)
type shared

(** [share ~sw ~limits ~leaving ~clock ~mono_clock application] is for
    connections that run in the domain of [sw].

    [leaving] is resolved when the server will stop soon. It goes on serving, but
    each connection ends with its next response, which says so: a client that
    knows does not send a request into a connection that is being closed. *)
val share :
  sw:Eio.Switch.t ->
  limits:Limits.t ->
  leaving:unit Eio.Promise.t ->
  clock:_ Eio.Time.clock ->
  mono_clock:_ Eio.Time.Mono.t ->
  application ->
  shared

(** [serve shared ~peer ~reset flow] serves the client at the other end of
    [flow] until one side ends the connection. The caller closes [flow]
    afterwards. [reset] is called when that would make a cut response look
    complete, and has to prevent it. It must not wait. *)
val serve :
  shared ->
  peer:Eio.Net.Sockaddr.stream ->
  reset:(unit -> unit) ->
  _ Eio.Flow.two_way ->
  unit

(** [finish shared] is for a server that stops. A connection between two
    requests ends at once, and one that is working on a request after its
    response. A new connection still has {!Limits.t.close} seconds to begin its
    first request. *)
val finish : shared -> unit
