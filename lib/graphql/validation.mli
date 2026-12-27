(** Whether an operation fits the schema: section 5 of the GraphQL specification. *)

(** [check shape ~introspection variables operation] is what the operation asks for. Nothing of
    the application has run for it but the functions that read arguments.
    @raise Refusal.Refused for the first rule that it breaks. *)
val check :
  Shape.t -> introspection:bool -> Variables.t -> Document.operation -> Selection.t list
