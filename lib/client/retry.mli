(** Another try, for a program that wants more than one. *)

(** [is_for_now status] is [true] for the answers that may be another one a moment
    later: 429, 502, 503 and 504. *)
val is_for_now : Http.Status.t -> bool

(** [may_pass reason] is [true] when the next try may find a server that works: the name was
    not found, there was no connection in time, or it ended before the head of a response
    was complete. A certificate that is not right stays so. *)
val may_pass : Error.reason -> bool

(** [by_chance limit] is a number between 0 and [limit] that nobody knows before. *)
val by_chance : float -> float

(** [pause ~random ~tries] is how long to wait after so many tries, in seconds: half a
    second after the first one, then twice as long each time, up to 30. Up to a half of it
    is left to [random], such as {!by_chance}: when a server comes back, not all clients ask
    in the same moment. *)
val pause : random:(float -> float) -> tries:int -> float

(** [asked_for headers ~now] is how long the server wants a client to wait: the field
    [Retry-After], in seconds or as a date. [now] is the time of the day. *)
val asked_for : Http.Header.t -> now:float -> float option
