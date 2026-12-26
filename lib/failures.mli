(** A request that fails: what the log says about it, and what its client is
    told. *)

(** ["GET /path"], for the log. Without the query, which can hold what does not
    belong there. *)
val line_of_request : Request.t -> string

(** The same from the head of the request. There is none when it could not be
    read. *)
val line_of_head : Kirin_http.Head.t option -> string

val with_backtrace : exn -> Printexc.raw_backtrace -> string
val explain : Kirin_http.Connection.failure -> string

(** [response ~line failure] writes [failure] to the log and is the answer to it.
    The client learns what it did wrong, and only that something is wrong with
    the server. *)
val response : line:string -> Kirin_http.Connection.failure -> Response.t
