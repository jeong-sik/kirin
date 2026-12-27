(** What a server has taken on, for all of its clients together.

    {!Limits} holds for each connection. Clients can keep to that, and still ask for more
    than there is memory for: a hundred requests on each of a thousand connections, or a
    thousand responses that nobody reads. *)

(** All domains of a server share one. *)
type t

(** [create ~requests ~unsent] is for a server that takes on [requests] at the same time,
    and [unsent] bytes of responses that wait for their clients.
    @raise Invalid_argument if one of them is less than 1. *)
val create : requests:int -> unsent:int -> t

(** {1 What there is} *)

(** [during_request t fn] is [fn ()], which counts as a request for as long as it runs. *)
val during_request : t -> (unit -> 'a) -> 'a

(** How many requests are not over. *)
val requests : t -> int

(** [add_unsent t n] is for [n] more bytes that wait, or fewer if [n] is negative. See
    {!Unsent}. *)
val add_unsent : t -> int -> unit

(** How many bytes wait for their clients. *)
val unsent : t -> int

(** {1 What there may be} *)

val max_requests : t -> int
val max_unsent : t -> int

(** Why no new work should begin, with the limit that was reached. *)
type full =
  | Too_many_requests of int
  | Too_much_unsent of int

val pp_full : Format.formatter -> full -> unit

(** [full t], for a request that counts already. *)
val full : t -> full option

(** [pressure t] is between 0 and 1. It says how much of the time that a client has for
    taking a response is to be taken away from it. As long as a quarter of
    {!max_unsent} waits it is 0, from a half on it is 1, and in between it rises
    evenly. So those that have waited the longest are cut first, long before a request
    is refused. *)
val pressure : t -> float
