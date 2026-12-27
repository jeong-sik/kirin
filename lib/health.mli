(* with val routes : Kirin.Router.route list *)
(** Answers for whoever asks how the server is: a load balancer, Kubernetes or a
    person.

    {[
      let health = Kirin.Health.create [ ("database", Kirin_db.health_check db) ] in
      Kirin.router (Kirin.Health.routes health @ routes)
    ]}

    @since 1.0.0
    @status stable *)

type status =
  | Healthy
  | Degraded of string  (** It works, but somebody should have a look. *)
  | Unhealthy of string

type check = unit -> status
type t

(** [create checks] has a name and a function for each thing that the server
    depends on. The checks run at the same time, for every question again, but each
    of them only once at a time: whoever asks while it runs gets the same answer.

    One that has no answer [within] seconds (0.5 unless given) is [Unhealthy]:
    Kubernetes waits one second for the whole response. It is cancelled then. If
    that does not end it, as with a statement that a database does not answer, it
    stays [Unhealthy] until it has ended.

    One that raises is [Unhealthy] too. Its exception is logged and not sent,
    because anybody may ask.

    The texts of [Degraded] and [Unhealthy] are sent.

    [build] is what {!handler} says about the program, for whoever wants to know if the new
    version is there already: [~build:[ ("version", "1.4.2"); ("commit", "b1946ac") ]].
    @raise Invalid_argument when a name is there twice. *)
val create : ?within:float -> ?build:(string * string) list -> (string * check) list -> t

(** [set_ready t false] says that the server is not ready, whatever the checks
    say, for example until it has filled its caches. *)
val set_ready : t -> bool -> unit

(** Why the server wants no requests now. *)
type not_ready =
  | Leaving  (** It was told to stop, see {!Request.server_is_leaving}. *)
  | Held_back  (** By {!set_ready}. *)
  | Failing  (** A check is [Unhealthy]. *)

(** [ready t req] is what {!ready_handler} answers with. The checks run only when
    nothing else is in the way. *)
val ready : t -> Request.t -> (unit, not_ready) result

(** [check t req] runs all checks, in the {!Request.background} of [req]. The result
    has the worst status, and one for each check in the order of {!create}. *)
val check : t -> Request.t -> status * (string * status) list

(** {1 Routes} *)

(** [routes t] is
    - [/live], [/livez]: {!live_handler}
    - [/ready], [/readyz]: {!ready_handler}
    - [/health], [/healthz]: {!handler}

    A load balancer takes a 421 or a 429 for a server that is not well. So {!Hosts.only} and
    {!Ratelimit.middleware} belong around the other routes only:
    {[
      Kirin.router
        (Kirin.Health.routes health
         @ Kirin.through
             [ Kirin.hosts [ "example.com" ]; Kirin.rate_limit 300 ~per:60. ]
             routes)
    ]} *)
val routes : t -> Router.route list

(** 200, whatever the checks say. A process that cannot answer has to be started again. A
    database that is gone is no reason for that.

    To have much to do is no reason either. But a server with as many requests as it may
    have refuses this one like all others, see {!Server.config}, and Kubernetes would
    start the program again. So let a second {!Server.run} answer such questions on a port
    of its own: it has limits of its own. *)
val live_handler : Request.t -> Response.t

(** 200, or 503 when the server should get no requests:
    [{"status":"not_ready","reason":"stopping"}]. The other reasons are
    ["held_back"] and ["unhealthy"]. *)
val ready_handler : t -> Request.t -> Response.t

(** What each check says, and for how many seconds the server has been running.
    503 when a check is [Unhealthy].
    {v
      {"status":"degraded","build":{"version":"1.4.2"},"uptime":12.5,
       "details":{"disk":{"status":"degraded","error":"90% full"}}}
    v}
    Without a [build] that part is not there. *)
val handler : t -> Request.t -> Response.t
