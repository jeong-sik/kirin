(** Kinds of text that {!Schema.string} can ask for. {!Schema.format} says what
    each of them is. *)

type t = [ `Date | `Date_time | `Email | `Http_url | `Uuid ]

(** The name of the format in JSON Schema. *)
val name : t -> string

(** Whether the whole of the text, which has to be UTF-8, is of this kind. *)
val matches : t -> string -> bool
