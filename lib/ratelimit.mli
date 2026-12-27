(** How many requests a client may send in some time.

    {[
      let login = Kirin.through [ Kirin.rate_limit 5 ~per:60. ] [ Kirin.post "/login" log_in ]
    ]}

    @since 1.0.0
    @status stable *)

(** A limit, with what each client has used of it. *)
type t

(** {1 Limits} *)

(** [create ~requests ~per] allows [requests] in [per] seconds. They may come all at
    once. After that there is one more every [per /. requests] seconds, so that a
    client that waits for its next one gets it soon, and has all of them again
    after [per] seconds.

    @raise Invalid_argument if [requests] is less than 1, or [per] is not above 0 or
    more than a billion. *)
val create : requests:int -> per:float -> t

(** [daily ~requests ~at:(hour, minute) ~utc_offset] allows [requests] in a day. All of
    them come back together when a new day begins: at this time, in a place that is
    [utc_offset] hours ahead of UTC, as in {!Schedule.daily}. So it can be told to
    people, as "40 a day, and again after midnight in Seoul":
    {[ let guesses = Kirin.Ratelimit.daily ~requests:40 ~at:(0, 0) ~utc_offset:9. ]}
    Shortly before and after that time, a client can have the limit twice.
    @raise Invalid_argument if [requests] is less than 1, or there is no such time or
    offset. *)
val daily : requests:int -> at:int * int -> utc_offset:float -> t

(** {1 What is kept}

    The count begins where a limit is made, so make it once, and not in a function that
    is called for every request. It is in the memory of this process: every process has
    its own, and one that starts again begins anew. Several domains can use it.

    What is known about a client is gone with the first request that comes [2 * per]
    seconds after its last one, or on the next day. Whoever can make up keys could fill
    the memory in the meantime. So when more than 100,000 clients have come, those who
    have been away for the longest time are forgotten, and have the whole limit again.
    The last 100,000 are always known. *)

(** {1 Counting} *)

(** [take t key] counts one request of [key]. It is [Ok remaining], how many more
    may come at once, or [Error seconds], how long it takes until the next one may
    come. A request that is refused does not count.

    For a limit that is not about addresses, such as the attempts to log in to one
    account:
    {[
      match Kirin.Ratelimit.take attempts user_name with
      | Ok _ -> check_password user_name password
      | Error seconds -> Kirin.Ratelimit.too_many ~retry_after:seconds
    ]}

    [key] can be a text that a client has sent: of one with more than 64 bytes, only
    the SHA-256 is kept. *)
val take : t -> string -> (int, float) result

(** {1 For requests} *)

(** A 429 with [Retry-After], in whole seconds. *)
val too_many : retry_after:float -> Response.t

(** [middleware ?key t] refuses a request with {!too_many} when its [key] has used up
    the limit. All responses, also the one to an exception, get [X-RateLimit-Limit],
    [X-RateLimit-Remaining] and [X-RateLimit-Reset], the seconds until all of the
    limit is there again. With one limit inside of another they are those of the
    inner one.

    [key] is {!client} unless given. It should be something that has been checked,
    such as the user of a session: whoever can make up a new key for every request
    has no limit.

    The questions of a load balancer should not count, see {!Health.val-routes}. *)
val middleware : ?key:(Request.t -> string) -> t -> Middleware.t

(** [client req] is the address in {!Request.client}. Behind a reverse proxy it needs
    {!Proxies.trust}, or all clients are one. Of an IPv6 address only the first 64
    bits count: a home has at least as many addresses as the other 64 can name, and
    could use a new one for every request. All connections over a Unix socket have
    the same key. *)
val client : Request.t -> string
