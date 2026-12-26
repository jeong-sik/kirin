(** Middleware module - Handler composition and built-in middlewares.

    @since 1.0.0
    @status stable *)

(** A function from a handler to another one, which does something before it, after
    it, or instead of it:
    {[
      let only_for_members handler req =
        if is_member req then handler req else Kirin.problem `Forbidden
    ]}
    It calls its handler with the request that it got, or with a copy that has more in
    its context, and in the same domain.

    The handler can raise, also because it is cancelled when the client leaves. So a
    middleware gives back what it has taken with [Fun.protect]. *)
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

(** [on_response change] makes [change req response] out of each response, also out of
    the one to a failure:
    {[
      let with_version =
        Kirin.on_response (fun _ response ->
          Kirin.Response.set_header "x-version" version response)
    ]}
    An exception of a handler goes through the middlewares as through any other
    function. So a transaction is rolled back, and a cache keeps nothing. But what
    comes after [let response = handler req in] is skipped, and that is wrong for a
    middleware whose work belongs to a 500 as well, such as the headers of CORS or a
    line in the log. [on_response] shows it the response that the client will get, and
    then the exception goes on.

    When the time of the handler is over, [change] gets the 504. When the client has
    left, it gets nothing.

    All middlewares of Kirin that add something to a response are made with this. *)
val on_response : (Request.t -> Response.t -> Response.t) -> t

(** [logger] logs request method, path, status, and timing to stderr. *)
val logger : t

(** [on_problem page] decides how errors look: those that handlers return with
    {!Response.problem}, those that the router and the middlewares inside make, and
    the one that an exception becomes.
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

(** [with_headers hs] adds headers [(name, value)] to every response, see
    {!on_response}. *)
val with_headers : (string * string) list -> t

(** [provide key value_of] makes [value_of req] known to all code that runs for [req],
    without passing it from function to function:
    {[
      let language : string Eio.Fiber.key = Eio.Fiber.create_key ()

      (* Deep in a view: *)
      let greeting () =
        match Eio.Fiber.get language with
        | Some "ko" -> "안녕하세요"
        | Some _ | None -> "Hello"

      let language_of req = Option.value (Kirin.query "lang" req) ~default:"en"
      let app = Kirin.provide language language_of @@ Kirin.router routes
    ]}
    The value is there in the handler, in the function of a streamed body or of an
    upgrade, which runs when the handler has returned, and in {!Request.background}. It is
    not there in the middlewares outside of this one, and not in another domain.

    A value that is gone when the handler has returned, such as a connection that somebody
    lends it, does not belong here. And what a handler needs itself is easier to find in
    its request, see {!Request.with_ctx}: [Eio.Fiber.get] works only inside of an event
    loop. *)
val provide : 'a Eio.Fiber.key -> (Request.t -> 'a) -> t

(** [timing] adds an [X-Response-Time] header to responses. *)
val timing : t
