(** What a document can say about a field or a fragment besides asking for it. *)

type t =
  | Skip  (** [@skip(if: true)] leaves it out. *)
  | Include  (** [@include(if: false)] leaves it out. *)

val all : t list
val name : t -> string
val doc : t -> string
val of_name : string -> t option

(** Both have the one argument [if: Boolean!]. *)
val arguments : Shape.argument list

(** [leaves_out directive given] is whether what has [directive] is left out. *)
val leaves_out : t -> (string * Input.value) list -> (bool, Input.problem) result
