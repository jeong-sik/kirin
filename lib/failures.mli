(** A request that fails: what the log says about it, and what its client is
    told. *)

(** ["GET /path"], for the log. Without the query, which can hold what does not
    belong there. *)
val line_of_request : Request.t -> string

(** The same from the head of the request. There is none when it could not be
    read. *)
val line_of_head : Kirin_http.Head.t option -> string

(** What has gone wrong and, for an exception, where. *)
val explain : Kirin_http.Connection.failure -> string * Printexc.raw_backtrace option

(** [response ~line failure] writes [failure] to the log and is the answer to it.
    The client learns what it did wrong, and only that something is wrong with
    the server. *)
val response : line:string -> Kirin_http.Connection.failure -> Response.t

(** {1 Exceptions}

    An exception of a handler goes through the middlewares as it is, so that a
    transaction is rolled back and nothing is taken for a success. The response to
    it is made once, by the first who asks for it, and kept with the request. *)

(** What a middleware gets from a handler that has used up its time. *)
exception Too_slow

(** Whether somebody has cancelled this fiber. Nobody waits for a response then. The
    exception does not tell: [Cancelled] also comes out of other work that a handler
    waits for. *)
val is_cancelled : unit -> bool

(** The answer to an exception when the application has nothing to say about it. *)
val on_exception : Request.t -> exn -> Printexc.raw_backtrace -> Response.t

(** [answer req exn backtrace] is the response to [exn], which has come out of a
    handler or a middleware for [req]. *)
val answer : Request.t -> exn -> Printexc.raw_backtrace -> Response.t

(** [answered handler req] is [handler req], or the {!answer} when that raises. It
    raises only when it is cancelled. *)
val answered : (Request.t -> Response.t) -> Request.t -> Response.t
