(** The texts that a server is sending, in all of its domains, and that its clients have not
    taken yet.

    Each of them counts once, also when it is on its way to a thousand clients: a file, a
    page from a cache and a message to all subscribers are in the memory once. *)

type t

val create : unit -> t

(** How many bytes they have together. *)
val bytes : t -> int

(** Texts with fewer bytes do not count: 4 KiB. A request needs more than that itself, and
    {!Load.max_requests} is for those. *)
val least : int

(** [during t texts fn] is [fn ()], and [texts] count for as long as it runs. *)
val during : t -> string list -> (unit -> 'a) -> 'a
