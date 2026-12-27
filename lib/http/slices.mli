(** Buffers for writing. Each is lent for one write and used again after it.

    A client that reads slowly keeps the buffer of its connection for a while,
    and a connection that writes nothing needs none. So the connections of one
    domain share a pool.

    When many clients are answered at the same time, all of them have a buffer.
    Most responses are short, so there are small ones too: of these the pool can
    keep enough. *)

type t

(** [create ~size] is a pool for one domain. The largest buffers have [size]
    bytes. *)
val create : size:int -> t

(** [lend t ~room fn] is [fn buffer]. The buffer has [room] bytes at least, or it
    is one of the largest. Nobody has cleared it, and after [fn] it belongs to
    somebody else. *)
val lend : t -> room:int -> (Cstruct.t -> 'a) -> 'a
