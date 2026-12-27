(** What a server asks of its application, and what it tells it. Nothing here depends on
    the version of HTTP. *)

(** {1 Requests} *)

(** The time that a handler has for its response. *)
type time = {
  set : float -> unit;
      (** [set seconds] is that many seconds from now, instead of what
          {!Limits.t.handler} has left. *)
  inside : 'a. (time -> 'a) -> ('a, [ `Timeout ]) result;
      (** [inside fn] gives [fn] the time that is left, and cancels it when that
          is over. [fn] uses the [time] it gets. Around [fn] the time stands still
          meanwhile, so there is some left for the answer to a [`Timeout].

          The writer of a streamed response can use this too, for what it does before its
          first bytes. It gets what the handler has left, and all calls together have no more
          than that. When a part of the response may have left, nothing else can be answered
          any more, and there is no limit. *)
}

(** No end, for a request that did not come over a connection. *)
val no_limit : time

type request = {
  head : Head.t;
  target : Target.t;
  body : Body.t;
  peer : Eio.Net.Sockaddr.stream;
  is_secure : bool;  (** It came over TLS. *)
  time : time;
  fork : 'a. (unit -> 'a) -> 'a Eio.Promise.or_exn;
      (** [fork fn] runs [fn] in a fiber that goes on when the handler has
          returned: the writer of a streamed body can wait for its result. It is
          cancelled when the response has been sent, and when the client leaves.
          What it raises is in the promise, and nowhere else. After the end of the
          request [fn] does not run, and the promise says so. *)
  timers : Timers.t option;
      (** The ones of the server. [None] when no server has read the request,
          but a test has made it. *)
}

(** {1 What can go wrong} *)

(** Why a request gets no response from its handler. *)
type failure =
  | Bad_head of Head.error
  | Bad_framing of Framing.error
  | Slow_head  (** The head did not arrive in time. *)
  | Bad_body of Body.error
      (** The handler let {!Body.Failed} through, or the writer of a streamed
          response before it sent something. *)
  | Slow_handler
      (** The handler has used up its time. Or {!Too_slow} came out of it, or out of the
          writer of a streamed response before that sent something. *)
  | Full of Load.full
      (** The server has too much to do. The handler was not called. *)
  | Raised of exn * Printexc.raw_backtrace  (** Any other exception of these. *)
  | Bad_response of string  (** It cannot be sent, see {!Response.problem}. *)

(** For those who get a [`Timeout] from {!time.inside} and have no answer of their own to it.
    What the client gets is then the answer to {!Slow_handler}. *)
exception Too_slow

val pp_failure : Format.formatter -> failure -> unit
val failure_status : failure -> Http.Status.t

(** A defect of the application that the client cannot be told. *)
type trouble =
  | Writer_failed of failure
      (** After its first bytes. The response was cut. *)
  | Upgraded_failed of failure  (** The function of {!Response.Upgrade} raised. *)
  | No_failure_response of failure
      (** [on_failure] raised, or its response cannot be sent. The client got the
          status alone. *)

val pp_trouble : Format.formatter -> trouble -> unit

(** {1 What has become of a request} *)

type ending =
  | Whole
      (** The operating system has taken the whole response. After an upgrade: its
          function has returned. *)
  | Cut  (** The application failed after the first bytes of the response. *)
  | Stalled  (** The client did not make room for the response in time. *)
  | Client_left
      (** It has closed the connection. With HTTP/2, it may also have given up this
          request alone, or have broken the rules. *)
  | Stopped  (** The server was cancelled. *)

type finished = {
  status : Http.Status.t option;  (** [None] when no response was begun. *)
  sent : int;
      (** Bytes that the operating system has taken for this client: the response
          with its head, and what an upgraded protocol has sent. *)
  seconds : float;  (** Since the first byte of the request. *)
  ending : ending;
}

(** {1 The application} *)

(** What it does with one request. [respond] and the functions of a response run in the
    fiber of the request. They are cancelled when the client closes the connection, which
    is noticed within about a second. A client that closes only its sending side has
    closed it. *)
type t = {
  respond : request -> Response.t;
  on_failure : Head.t option -> failure -> Response.t;
      (** The response to send instead. There is no head when the request could
          not be read. *)
  amend : Response.t -> Response.t;
      (** Has the last word on each response, also on those that the server makes
          itself. It must not raise. *)
  report : Head.t option -> trouble -> unit;
  on_finished : Head.t option -> finished -> unit;
      (** Called once, when the request is over: for a stream that is after its last
          byte. It must neither wait nor raise. A connection that ends before the
          head of a request is complete has not made one. *)
}
