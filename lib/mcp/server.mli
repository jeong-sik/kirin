(** What a server has, and what it answers. Nothing here knows how a message
    arrives. *)

(** It never changes. *)
type 'p t

val make :
  ?title:string -> ?instructions:string -> name:string -> version:string -> 'p Feature.t list -> 'p t

(** The answer to [initialize], with which a client of the older revisions
    begins. *)
val initialize : 'p t -> Jsonrpc.params -> Jsonrpc.reply

type 'p answer =
  | Unknown_method
  | At_once of Jsonrpc.reply
  | Work of ('p Call.t -> Jsonrpc.reply)
      (** Runs a function of the application. What it raises is logged, and is a
          reply that says no more than that it has failed. Only when the fiber
          is being cancelled, [Cancelled] passes through. *)

(** [answer t era meth params] is the answer to any other request. *)
val answer : 'p t -> Revision.era -> string -> Jsonrpc.params -> 'p answer
