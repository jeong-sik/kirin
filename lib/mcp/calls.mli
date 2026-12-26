(** The calls of one client that are running, so that it can take one back.
    Every domain can use them. *)

type t

val create : unit -> t

(** [run t id fn] is [Some (fn ())], or [None] when the client has cancelled the
    call [id] meanwhile. Then [fn] was cancelled too. *)
val run : t -> Jsonrpc.id -> (unit -> 'a) -> 'a option

(** [cancel t params] does what a [notifications/cancelled] with these parameters
    asks for. The call may have ended a moment ago: then this does nothing. *)
val cancel : t -> Jsonrpc.params -> unit

val cancel_all : t -> unit
