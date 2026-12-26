(** Secrets that a client has to know, such as an API key.

    @since 3.0.0
    @status stable *)

(** [equal a b] is [String.equal a b]. For two texts of one length, the time it
    takes does not tell how much of them is the same. The time that
    [String.equal] takes does, and a client that measures many answers can find
    out a secret from it, byte by byte.

    A client can still learn how long the secret is. *)
val equal : string -> string -> bool
