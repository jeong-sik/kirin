(** Reading a value with a schema, see {!Schema.decode}. *)

open Schema_type

val json : max_errors:int -> 'a t -> Yojson.Safe.t -> ('a, error list) result

val pairs :
  max_errors:int ->
  files:(string * Multipart.file) list ->
  'a fields ->
  (string * string) list ->
  ('a, error list) result
