(** The calls that are running, so that a client can take one back with a message.
    Every domain can use them. *)

(** ['client] is what tells one client from another. *)
type 'client t

val create : unit -> 'client t

(** [run t client id fn] is [Some (fn ())], or [None] when [client] has cancelled
    its call [id] meanwhile. Then [fn] was cancelled too. *)
val run : 'client t -> 'client -> Jsonrpc.id -> (unit -> 'a) -> 'a option

(** [cancel t client params] does what a [notifications/cancelled] with these
    parameters asks for. The call may have ended a moment ago, or be the one of
    another client: then this does nothing. *)
val cancel : 'client t -> 'client -> Jsonrpc.params -> unit
