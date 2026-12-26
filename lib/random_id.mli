(** Random hexadecimal digits, for the ids of requests and traces.

    Two processes, two domains and a process that was forked do not make the same ones.
    They tell things apart, and are no secrets. *)

(** 32 digits, not all of them 0. *)
val long : unit -> string

(** 16 digits, not all of them 0. *)
val short : unit -> string
