(** From a document to something that runs. *)

(** [prepare schema ~introspection ~variables operation] has checked everything, and has
    called no resolver. *)
val prepare :
  'ctx Schema.t ->
  introspection:bool ->
  variables:(string * Yojson.Safe.t) list ->
  Document.operation ->
  ('ctx Execution.t, Refusal.t) result

(** [answer schema limits ~introspection ~context asked] is the answer to a query or a
    mutation, or says why there is none. A subscription has more than one answer, so that is
    refused. [context] is called when it is certain that the operation runs. *)
val answer :
  'ctx Schema.t ->
  Limits.t ->
  introspection:bool ->
  context:(unit -> 'ctx) ->
  Asked.t ->
  Yojson.Safe.t
