(** The connection to a server as the operating system has it, below TLS. It remembers
    what nobody can find out afterwards. *)

type t

val create : Network.flow -> t

val flow : t -> Network.flow

(** The bytes that the operating system has taken so far. *)
val written : t -> int

(** [was_cut t] is [true] when reading has ended with an error, such as a reset, and
    not because the server has closed the connection. *)
val was_cut : t -> bool
