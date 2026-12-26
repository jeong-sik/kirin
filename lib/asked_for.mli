(** What a client has asked for, as the log, the metrics and the tracer say it.

    That is without the query, which can hold what does not belong there. A client can
    make the rest long, too: then only the beginning is here, see
    {!Log_text.max_from_client}. *)

val meth : Http.Method.t -> string
val path : Kirin_http.Head.t -> string

(** The version of HTTP: ["1.0"], ["1.1"] or ["2"]. *)
val version : Kirin_http.Head.t -> string

(** ["GET /users/42"]. *)
val line : Http.Method.t -> string -> string

(** The same from the head of the request. There is none when it could not be read. *)
val line_of_head : Kirin_http.Head.t option -> string
