(** Buffers for writing. Each is lent for one write and used again after it.

    A client that reads slowly keeps the buffer of its connection for a while,
    and a connection that writes nothing needs none. So the connections of one
    domain share a pool. *)

type t

(** [create ~size] is a pool of buffers of [size] bytes, for one domain. *)
val create : size:int -> t

(** [lend t fn] is [fn buffer]. Nobody has cleared the buffer, and after [fn] it
    belongs to somebody else. *)
val lend : t -> (Cstruct.t -> 'a) -> 'a
