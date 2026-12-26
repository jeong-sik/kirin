(** What a server has, and what it answers. Nothing here knows how a message
    arrives. *)

type 'p t

val make :
  ?title:string -> ?instructions:string -> name:string -> version:string -> 'p Feature.t list -> 'p t

(** [choose server_of] is the server that [server_of] has for a caller. Each request
    asks once. *)
val choose : ('p -> 'p t) -> 'p t

(** [initialize t watch params] is the answer to the request of this name, with which
    a client of the older revisions begins. *)
val initialize : 'p t -> 'p Watch.t -> Jsonrpc.params -> Jsonrpc.reply

(** What a client gets when a function of the application has raised. *)
val internal_error : Jsonrpc.reply

type answer =
  | Unknown_method of Jsonrpc.error
  | At_once of Jsonrpc.reply
  | Work of (report:(Call.progress -> unit) -> Jsonrpc.reply)
      (** Runs functions of the application. What they raise is in the log, and in a
          reply that says no more than that something has failed. Only when somebody
          cancels the fiber, this raises [Cancelled]. *)

(** [answer t watch era meth params] is the answer to any other request, which [watch]
    has watched from its beginning. When the answer is there, the call is over for
    [watch], too. *)
val answer : 'p t -> 'p Watch.t -> Revision.era -> string -> Jsonrpc.params -> answer
