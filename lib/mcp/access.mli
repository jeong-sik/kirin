(** Who may call, and what the others are told: the authorization part of the
    protocol, which builds on RFC 6750 and RFC 9728. *)

type denial = Unauthenticated | Insufficient_scope of string list | Answer of Kirin.Response.t
type oauth = { resource : string; authorization_servers : string list; scopes : string list }
type 'p t

val anyone : unit t
val make : ?oauth:oauth -> id:('p -> string) -> (Kirin.Request.t -> ('p, denial) result) -> 'p t

(** Who is calling, or the response for somebody who may not. *)
val check : 'p t -> Kirin.Request.t -> ('p, Kirin.Response.t) result

(** Tells one caller from another. *)
val id : 'p t -> 'p -> string

(** The pattern of the route at which clients look for the authorization server, and
    what they find there. *)
val metadata : 'p t -> (string * Yojson.Safe.t) option
