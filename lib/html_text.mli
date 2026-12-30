(** Text inside HTML. *)

(** [escape text] replaces ampersands, angle brackets and both kinds of quotes,
    for HTML text and for attribute values in quotes. *)
val escape : string -> string

(** [add_escaped out text] adds [escape text] to [out]. *)
val add_escaped : Buffer.t -> string -> unit
