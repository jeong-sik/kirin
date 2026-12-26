(** What the server keeps for clients of the older revisions between two
    requests. Every domain can use it. *)

(** It keeps 10000 sessions at most, and each for a day after it was used last. A
    new one takes the place of the one that was not used for the longest time.
    The client of that one is told that it does not exist, and begins anew. *)
type t

val create : unit -> t

(** [start t ~now ~owner] is the id of a new session, which nobody can guess. *)
val start : t -> now:float -> owner:string -> string

(** [find t ~now ~owner id] is the calls of the session. It is [None] for a
    session of somebody else too. *)
val find : t -> now:float -> owner:string -> string -> Calls.t option

(** [stop t ~now ~owner id] ends the session and its calls. [false] when [find]
    would be [None]. *)
val stop : t -> now:float -> owner:string -> string -> bool
