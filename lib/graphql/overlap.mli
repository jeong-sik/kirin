(** Fields that have one name in the answer, such as [cat { name }] and [cat { age }]. They
    become one field. So they have to be the same field with the same arguments, or have to be
    asked of objects of different types: section 5.3.2 of the GraphQL specification.

    One rule of that section is not checked: that fields of different objects with one name
    in the answer have types that look the same. The answer is right without it, only tools
    that make types from a document need it. *)

(** [check shape root selections] looks at everything below [root]. The fields and types of
    [selections] have to exist.
    @raise Refusal.Refused *)
val check : Shape.t -> Shape.composite -> Document.selection list -> unit
