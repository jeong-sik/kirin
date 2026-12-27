(** The fields [__schema] and [__type], with which tools ask for the schema itself: section 4
    of the GraphQL specification. *)

(** For the root of the queries. They look at the description only when somebody asks, so
    it can be made with them. *)
val fields : Shape.t Lazy.t -> ('ctx, unit) Output.field list

(** Whether a field of the root is one of them. [__typename] is not: it says nothing about
    the schema. *)
val is_field : string -> bool

(** Whether [field] of the type [parent] is a list that leads back to types, so that a small
    document can ask for a very large answer: [fields { type { fields { type … } } }]. *)
val is_list_of_types : parent:string -> string -> bool
