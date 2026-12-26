(** Middleware module - Handler composition and built-in middlewares.

    @since 1.0.0
    @status stable *)

(** Middleware type: transforms a handler into another handler. *)
type t = Router.middleware

(** [id] is the identity middleware (passes through unchanged). *)
val id : t

(** [compose m1 m2] composes two middlewares (m1 applied first). *)
val compose : t -> t -> t

(** [pipeline middlewares] composes a list of middlewares left-to-right. *)
val pipeline : t list -> t

(** [apply mw handler] applies middleware [mw] to [handler]. *)
val apply : t -> Router.handler -> Router.handler

(** Infix composition operator. [m1 >> m2] is [compose m1 m2]. *)
val ( >> ) : t -> t -> t

(** [logger] logs request method, path, status, and timing to stderr. *)
val logger : t

(** [on_problem page] decides how errors look: those that handlers return with
    {!Response.problem}, and those that the router and the middlewares inside make.
    [page req status problem] is a response with the text:
    {[
      let page req status problem =
        Kirin.html (Layout.page req ~title:(Kirin.Problem.title ~status problem))

      let app = Kirin.on_problem page @@ Kirin.logger @@ Kirin.router routes
    ]}
    Its body is used and its headers. The status stays that of the problem, so an
    error page cannot go out as a 200, and so do the headers that say more about
    the error, such as [Allow] and [Retry-After].

    A scope can have its own, for errors in JSON below ["/api"] for example. The
    nearest one around a handler decides. It can also leave a problem to the next
    one outside: [Response.make ~status (`Problem problem)]. *)
val on_problem : (Request.t -> Http.Status.t -> Problem.t -> Response.t) -> t

(** [time_limit seconds] gives handlers [seconds] instead of
    {!Kirin_http.Limits.t.handler}, for a route or for a group:
    {[ Kirin.through [ Kirin.time_limit 120. ] [ Kirin.get "/report" report ] ]}
    [infinity] is no limit.
    @raise Invalid_argument if [seconds] is not more than 0. *)
val time_limit : float -> t

(** CORS configuration. *)
type cors_config = {
  origins : string list;
  methods : string list;
  headers : string list;
  credentials : bool;
  max_age : int option;
}

(** Default CORS configuration (allows all origins). *)
val default_cors_config : cors_config

(** [cors ?config ()] creates a CORS middleware. *)
val cors : ?config:cors_config -> unit -> t

(** [with_headers hs] adds headers [(name, value)] to every response. *)
val with_headers : (string * string) list -> t

(** [timing] adds an [X-Response-Time] header to responses. *)
val timing : t
