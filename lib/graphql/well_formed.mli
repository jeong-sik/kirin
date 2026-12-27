(** Whether the types of an application make a schema: the rules "Type Validation" in
    section 3 of the GraphQL specification. Clients and their tools count on them, and so do
    the checks of a document. *)

(** @raise Invalid_argument with the first thing that is wrong, and where it is. *)
val check : Shape.t -> unit
