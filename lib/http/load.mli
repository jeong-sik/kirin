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

val max_requests : t -> int
val max_unsent : t -> int

(** {1 Requests} *)

(** Why a server does not take on a request, with the limit that was reached. *)
type full =
  | Too_many_requests of int
  | Too_much_unsent of int

val pp_full : Format.formatter -> full -> unit

(** [during_request t fn] is [fn (Ok ())] when there is room for one more request, which
    counts for as long as that runs. Otherwise it is [fn (Error why)]. Then nothing counts:
    who hears that there is no room takes none away from the next one. *)
val during_request : t -> ((unit, full) result -> 'a) -> 'a

(** How many requests were taken on and are not over. *)
val requests : t -> int

(** {1 Responses} *)

(** [while_kept t texts fn] is [fn ()]. For as long as it runs, [texts] count as bytes that
    wait for a client. See {!Unsent}: one that is there already counts no second time. *)
val while_kept : t -> string list -> (unit -> 'a) -> 'a

(** [while_sent t texts fn] is [while_kept t texts fn] for a [fn] that waits for one client:
    until it has taken [texts], or until it can take something at all. *)
val while_sent : t -> string list -> (unit -> 'a) -> 'a

(** How many bytes wait for their clients. *)
val unsent : t -> int

(** How many responses wait for their clients, also those that say that there is no room. *)
val waiting : t -> int

(** [pressure t] is between 0 and 1. It says how much of the time that a client has for
    taking a response is to be taken away from it. As long as a quarter of {!max_unsent}
    waits it is 0, from a half on it is 1, and in between it rises evenly. The same goes for
    {!waiting} and {!max_requests}, and the higher one counts: a response of a few bytes
    that nobody takes keeps the place of a request. So clients that take nothing have to go
    long before a request is refused. *)
val pressure : t -> float

(** [is_swamped t] is [true] when as many responses wait as there may be requests. Whoever
    can refuse a request without a response does that then, because the responses that say
    that there is no room need memory too. *)
val is_swamped : t -> bool
