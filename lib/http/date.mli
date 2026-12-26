(** Dates in header fields (RFC 9110 §5.6.7). *)

(** [to_string seconds] is the time [seconds] after the epoch:
    ["Sun, 06 Nov 1994 08:49:37 GMT"]. *)
val to_string : float -> string

(** [parse text] is the time in seconds after the epoch. It reads the three formats
    that a date can have: ["Sun, 06 Nov 1994 08:49:37 GMT"],
    ["Sunday, 06-Nov-94 08:49:37 GMT"] and ["Sun Nov  6 08:49:37 1994"]. [None] for
    any other text, for a day that does not exist, and for one that was another day
    of the week. *)
val parse : string -> float option

(** The date for the Date field. It is formatted once per second. *)
type clock

val clock : _ Eio.Time.clock -> clock
val now : clock -> string
