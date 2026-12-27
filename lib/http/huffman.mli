(** The code that HPACK has for texts (RFC 7541, Appendix B). A character that is
    frequent in header fields has few bits. *)

(** [length s] is the number of bytes that {!encode} writes. *)
val length : string -> int

val encode : Buffer.t -> string -> unit

(** [decode s ~from ~length] is the text whose code is in these bytes of [s].
    [None] means that they are not the code of a text. *)
val decode : string -> from:int -> length:int -> string option
