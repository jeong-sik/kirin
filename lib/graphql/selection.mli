(** What a client asks for, after all checks: every field exists, the variables have their
    values, and what a directive leaves out is not there. *)

type t =
  | Field of field
  | On of { objects : Shape.Name_set.t; below : t list }
      (** A fragment: only for the objects with these names. *)

and field = {
  key : string;  (** Its name in the answer. *)
  name : string;
  arguments : (string * Input.value) list;
  below : t list;
}

(** [fields_of name selections] is what they ask of the object with this name, in the order
    of the document. What is there several times under one [key] is one field, with all that
    was below them. *)
val fields_of : string -> t list -> field list

(** See {!Kirin_graphql.info}. *)
val wants : t list -> string list -> bool
