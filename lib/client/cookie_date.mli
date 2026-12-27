(** The date in the attribute [Expires] of a cookie.

    HTTP has three formats for a date, see {!Kirin_http.Date}. Servers write many others
    here, so browsers look for the parts, wherever they are
    (draft-ietf-httpbis-rfc6265bis-22, §5.1.1). *)

(** [parse text] is the time in seconds after the epoch. [text] has to have these parts,
    in any order and with anything around them: a time of the day with seconds, a day of
    the month, the first three letters of a month, and a year, of which two digits are
    enough. Everything else has no meaning, also a day of the week that is not the right
    one, and a time zone. [None] for a date that does not exist, and before 1601. *)
val parse : string -> float option
