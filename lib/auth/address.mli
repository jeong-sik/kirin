(** [with_query pairs url] is [url] with [pairs] added to its query. *)
val with_query : (string * string) list -> string -> string
