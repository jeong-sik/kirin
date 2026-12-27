(** The texts that one domain is sending, and that its clients have not taken yet.

    Each of them counts once, also when it is on its way to a thousand clients: a file, a
    page from a cache and a message to all subscribers are in the memory once. *)

type t

(** [create load] is for one domain. What it counts goes into [load]. *)
val create : Load.t -> t

(** Texts with fewer bytes do not count: 4 KiB. A request needs more than that itself, and
    {!Load.max_requests} is for those. *)
val least : int

(** [during t texts fn] is [fn ()], and [texts] count for as long as it runs. *)
val during : t -> string list -> (unit -> 'a) -> 'a
