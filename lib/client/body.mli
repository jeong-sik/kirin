(** The body of a response, as the client sees it from inside.
    {!Kirin_client.Body} documents what a program sees of it. *)

type t

val source : t -> Eio.Flow.source_ty Eio.Resource.t
val to_string : t -> string
val of_string : string -> t

(** [of_connection content ~end_reading ~limit] is for the connection. [limit] is for
    {!to_string}, and {!source} has none: that is why [content] has to be without
    one. [end_reading ()] lets a read of [content] fail that is waiting. *)
val of_connection : Kirin_http.Body.t -> end_reading:(unit -> unit) -> limit:int -> t

(** How long a part of the body may be that somebody keeps in memory. *)
val limit : t -> int

(** [fail t reason] raises {!Error.Failed}. Every read of [t] raises the same exception
    from then on, also when it fails for another reason. *)
val fail : t -> Error.reason -> 'a

(** [end_use t] is the end of the function that has got [t]. To read it after that
    raises [Invalid_argument], and so does a read that is still waiting. *)
val end_use : t -> unit

(** [has_failed_with t exn] is [true] when [exn] is what reading [t] raises, and not the
    failure of another response. *)
val has_failed_with : t -> exn -> bool
