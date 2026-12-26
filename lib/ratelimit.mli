(** How many requests a client may send in some time.

    {[
      let login = Kirin.through [ Kirin.rate_limit 5 ~per:60. ] [ Kirin.post "/login" log_in ]
    ]}

    @since 1.0.0
    @status stable *)

(** A limit, with what each client has used of it. *)
type t

(** [create ~requests ~per] allows [requests] in [per] seconds. They may come all at
    once. After that there is one more every [per /. requests] seconds, so that a
    client that waits for its next one gets it soon, and has all of them again
    after [per] seconds.

    The count begins here, so make a limit once and not in a function that is called
    for every request. It is kept in the memory of this process: every process has
    its own. It can be used from several domains. What is known about a client is
    gone with the first request that comes [2 * per] seconds after its last one.

    @raise Invalid_argument if [requests] is less than 1, or [per] is not above 0 or
    more than a billion. *)
val create : requests:int -> per:float -> t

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

(** A 429 with [Retry-After], in whole seconds. *)
val too_many : retry_after:float -> Response.t

(** [middleware ?key t] refuses a request with {!too_many} when its [key] has used up
    the limit. All responses, also the one to an exception, get [X-RateLimit-Limit],
    [X-RateLimit-Remaining] and [X-RateLimit-Reset], the seconds until all of the
    limit is there again. With one limit inside of another they are those of the
    inner one.

    [key] is {!client} unless given. It should be something that has been checked,
    such as the user of a session: whoever can make up a new key for every request
    has no limit. *)
val middleware : ?key:(Request.t -> string) -> t -> Middleware.t

(** [client req] is the address in {!Request.client}. Behind a reverse proxy it needs
    {!Proxies.trust}, or all clients are one. Of an IPv6 address only the first 64
    bits count: a home has at least as many addresses as the other 64 can name, and
    could use a new one for every request. All connections over a Unix socket have
    the same key. *)
val client : Request.t -> string
