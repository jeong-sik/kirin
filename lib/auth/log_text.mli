(** [schema_errors errors] is one line for a log, such as
    ["data.team this field is required"]. The text that was read is not in it. *)
val schema_errors : Kirin.Schema.Error.t list -> string
