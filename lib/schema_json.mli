(** Writing a schema as JSON Schema, see {!Schema.json_schema}. *)

val json_schema : 'a Schema_type.t -> Yojson.Safe.t
