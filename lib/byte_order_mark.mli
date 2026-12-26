(** The character U+FEFF that editors on Windows write at the start of a file.
    Internal to the library. *)

(** [strip text] is [text] without one mark at its start. *)
val strip : string -> string
