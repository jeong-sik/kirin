(** See {!Kirin_testing.Connection}. *)

type t

val connect : Hosts.t -> string -> t
val pair : Hosts.t -> t * Wire.socket
val flow : t -> Wire.socket
val send : t -> string -> unit
val leave : t -> unit
val reset : t -> unit
val take_only : t -> int -> unit
val received : t -> string
val writes : t -> (float * string) list
val bytes_read : t -> int
val ended_at : t -> float option
val await_closed : t -> float
val is_closed : t -> bool
