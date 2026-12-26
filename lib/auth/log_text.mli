(** [schema_errors errors] is one line for a log, such as
    ["data.team this field is required"]. The text that was read is not in it. *)
val schema_errors : Kirin.Schema.Error.t list -> string

(** [one_line text] is [text] with a space for each control character. A line break that
    somebody has sent could look like the start of another entry. *)
val one_line : string -> string
