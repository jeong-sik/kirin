(** HTML as a tree, and how it is written. {!Html} makes the trees. *)

(** A name and a value, or nothing. *)
type attribute = (string * string) option

type t =
  | Text of string  (** Is escaped. *)
  | Raw of string  (** Is written as it is. *)
  | Group of t list
  | Void of { name : string; attributes : attribute list }  (** Has no end tag. *)
  | Element of { name : string; attributes : attribute list; content : t list }

(** [to_string t] is the HTML text of [t]. The names in [t] are written as they are. *)
val to_string : t -> string
