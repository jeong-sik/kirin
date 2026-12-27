(** Text inside HTML. *)

(** [escape text] is [text] for a browser: the content of an element, or the value of an
    attribute in quotes. Ampersands, angle brackets and both kinds of quotes are written as
    references. So is a carriage return, because a browser makes a line feed of every other
    one. A NUL becomes U+FFFD: HTML has no way to write it. *)
val escape : string -> string

(** [add_escaped out text] adds [escape text] to [out]. *)
val add_escaped : Buffer.t -> string -> unit
