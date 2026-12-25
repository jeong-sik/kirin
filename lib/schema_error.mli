(** What the errors of a schema look like outside. *)

val message : Schema_type.code -> string

(** An error in an answer: [name] is for programs and [text] for people. *)
type entry = { path : string list; name : string; text : string }

(** The one shape of all answers about bad input, see {!Schema.errors_to_json}. *)
val entries_to_json : entry list -> Yojson.Safe.t

val to_json : Schema_type.error list -> Yojson.Safe.t
