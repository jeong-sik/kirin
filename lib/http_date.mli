(** Dates that clients send (RFC 9110, 5.6.7). {!Kirin_http.Date} writes them.
    Internal to the library. *)

(** [parse text] is the time in seconds since the epoch. It reads all three
    formats that a date can have:
    ["Sun, 06 Nov 1994 08:49:37 GMT"], ["Sunday, 06-Nov-94 08:49:37 GMT"] and
    ["Sun Nov  6 08:49:37 1994"]. [None] for any other text, for a day that does
    not exist, and for one that was another day of the week. *)
val parse : string -> float option
