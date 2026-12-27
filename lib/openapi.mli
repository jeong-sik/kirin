(** Writing what routes say about themselves as an OpenAPI document, see {!Api.document}. *)

(** @raise Invalid_argument if {!Router.router} refuses the routes, and if two of them
      cannot be in one document. *)
val document :
  ?description:string ->
  ?servers:string list ->
  title:string ->
  version:string ->
  Router.route list ->
  Yojson.Safe.t
