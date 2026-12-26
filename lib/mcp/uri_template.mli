(** Addresses with variables: the part of RFC 6570 that can be read backwards in
    one way only. [{name}] stands for characters without a [/], and [{+name}],
    which has to be the end, for any. *)

type t

(** @raise Invalid_argument for anything else: other expressions of RFC 6570, a
    template without a variable, two variables with nothing between them. *)
val parse : string -> t

(** In the order of the template. *)
val variables : t -> string list

(** [values t uri] is what the variables have to be for [uri], percent-decoded.
    A value has at least one character. *)
val values : t -> string -> (string * string) list option
