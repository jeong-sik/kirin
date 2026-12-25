(** Dates in header fields (RFC 9110 §5.6.7). *)

(** [to_string seconds] is the time [seconds] after the epoch:
    ["Sun, 06 Nov 1994 08:49:37 GMT"]. *)
val to_string : float -> string

(** The date for the Date field. It is formatted once per second. *)
type clock

val clock : _ Eio.Time.clock -> clock
val now : clock -> string
