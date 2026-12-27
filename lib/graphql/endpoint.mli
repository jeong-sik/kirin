(** GraphQL over HTTP, and subscriptions over server-sent events. The table in [docs/API.md]
    has all statuses and media types. *)

(** See {!Kirin_graphql.handler}. *)
val handler :
  ?limits:Limits.t ->
  ?introspection:bool ->
  context:(Kirin.Request.t -> 'ctx) ->
  'ctx Schema.t ->
  Kirin.Request.t ->
  Kirin.Response.t
