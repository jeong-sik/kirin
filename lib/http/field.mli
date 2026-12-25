(** Names and values of header fields (RFC 9110 §5). *)

(** Letters, digits and ["!#$%&'*+-.^_`|~"]: what names of fields and methods
    are made of. *)
val is_token_char : char -> bool

(** [is_token s] is [true] when [s] is a possible name: at least one character,
    all of them {!is_token_char}. *)
val is_token : string -> bool

(** Every byte but the control characters; a tab is allowed. *)
val is_value_char : char -> bool

(** [is_valid (name, value)] is [true] when both can be sent: a line break in
    the value, for one, would let the rest of it go on as another field. *)
val is_valid : string * string -> bool

(** [parse s ~start ~stop] reads the field line that [s] holds from [start] up
    to, not including, [stop]: a name, a colon directly after it, and a value,
    which is returned without the spaces and tabs around it. [None] for
    anything else, such as a value continued from the line before. *)
val parse : string -> start:int -> stop:int -> (string * string) option

(** [members headers name] is the members of the comma-separated field [name],
    in lower case, from all the lines it is spread over, and without the empty
    ones: [["keep-alive"; "upgrade"]] for ["Connection: keep-alive, Upgrade"].
    For fields whose members have no quoted strings, such as Connection. *)
val members : Http.Header.t -> string -> string list
