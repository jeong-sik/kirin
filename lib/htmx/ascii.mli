(** Texts for header fields. A browser reads each byte of a field as one letter, so letters
    that are not in ASCII have to be written as escapes. For JSON there is
    {!Kirin.Json.for_header}. *)

(** [address a] leads to the same place as [a]. *)
val address : string -> string

(** [selector s] finds the same elements as the CSS selector [s]. *)
val selector : string -> string
