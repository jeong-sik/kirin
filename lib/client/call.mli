(** A request with everything that belongs to it: redirects, further tries, and the time
    for all of them together. *)

type client

val client :
  sw:Eio.Switch.t ->
  clock:_ Eio.Time.clock ->
  mono_clock:_ Eio.Time.Mono.t ->
  random:(float -> float) ->
  trust:Trust.t ->
  allow:(Eio.Net.Ipaddr.v4v6 -> bool) ->
  Network.t ->
  client

(** [with_cookies client] is [client] with a jar of its own, which is empty at first. *)
val with_cookies : client -> client

(** [cookies client ~from url] is what a request for [url] would carry now. *)
val cookies : client -> from:Cookies.from -> Url.t -> (string * string) list

(** [keep_cookies client url headers] is for a response from [url]. *)
val keep_cookies : client -> Url.t -> Http.Header.t -> unit

(** [run client message ~limits ~redirects ~retries use] is [Ok (use whole response)] for
    the response that counts. [whole] is the limit for the time of all this, and goes on
    while [use] runs unless [use] takes it back. *)
val run :
  client ->
  Message.t ->
  limits:Limits.t ->
  redirects:int ->
  retries:int ->
  (Kirin_http.Timers.limit -> Body.t Response.t -> 'a) ->
  ('a, Error.t) result
