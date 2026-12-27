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

(** [without_waiting t fn] is [Some (fn ())] when all that [fn] reads has arrived, and
    [None] as soon as [fn] would have to wait for more. [fn] reads from {!flow}, or from
    TLS on top of it. Nobody else may read meanwhile. *)
val without_waiting : t -> (unit -> 'a) -> 'a option
