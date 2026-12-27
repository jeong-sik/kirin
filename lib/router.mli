(* with
   exception Out_of_stock
   module Alarm : sig val ring : exn -> unit end *)
(** Routes: which handler answers a request.

    {[
      let app =
        Kirin.router
          [
            Kirin.get "/" home;
            Kirin.get "/users/:id" user;
            Kirin.post "/users" create_user;
            Kirin.get "/files/*" file;
          ]
    ]}

    {2 Patterns}

    A pattern is a path. A segment that begins with a colon is a parameter: it
    stands for any segment that is not empty, and {!Request.param} is its value.
    A star at the end stands for all that follows, see {!Request.rest}.

    A pattern is compared with the decoded path, so it has the characters
    themselves: ["/café"] and not ["/caf%C3%A9"].

    When several patterns fit, the most specific one that has the method is taken,
    whatever the order of the list: from left to right, a segment that is there
    word for word goes before a parameter, and a parameter before the star. Two
    routes for the same requests are an error when the router is made.

    {2 What the router answers itself}

    - HEAD goes to the handler for GET. The server leaves the body out.
    - OPTIONS gets a 204 with the methods in [Allow].
    - Another method that the path does not have gets a 405 with [Allow].
    - A path that has a route only with a slash at the end, or only without one, is
      sent there with a 308.
    - Any other path gets a 404.

    The errors are {{!Response.problem}problems}. All of these answers go through
    the middlewares around the router, and through those of the {{!scope}scope} that
    has the path.

    {2 When a handler fails}

    An exception goes through the middlewares as it is, and becomes a response at
    the end: a 500, or a 400, 408 or 413 when it was the body of the request that
    could not be read. A handler that takes too long is cancelled, and the response
    is a 504. {!Middleware.on_response} shows this response to a middleware that has
    something to add, such as the headers of CORS.

    @since 1.0.0
    @status stable *)

type handler = Request.t -> Response.t

(** See {!Middleware.t}. *)
type middleware = handler -> handler

(** A method, a pattern and a handler. *)
type route

(** {1 Routes}

    @raise Invalid_argument if no path can fit the pattern, and for one that says
    something else than it seems to: without a slash at the beginning, with a star
    in the middle, with [?], [#] or [%], with a parameter whose name goes on with
    something else, as in ["/:name.json"], or with two parameters of the same name.
    Only at the beginning of a segment is a colon something special:
    ["/reports:run"] is a text. *)

val route : Http.Method.t -> string -> handler -> route
val get : string -> handler -> route
val post : string -> handler -> route
val put : string -> handler -> route
val patch : string -> handler -> route
val delete : string -> handler -> route

(** For a HEAD that shall not run the handler for GET. *)
val head : string -> handler -> route

(** For an answer that has more than [Allow]. *)
val options : string -> handler -> route

(** {1 Groups} *)

(** [scope prefix middlewares routes] puts [prefix] before the patterns of
    [routes]. The paths below [prefix] belong to the scope, and go through
    [middlewares], the first one outermost. That includes the paths that have no
    route:
    {[
      Kirin.router
        (Kirin.get "/*" page
         :: Kirin.scope "/admin" [ only_for_admins ]
              [ Kirin.get "/" dashboard; Kirin.get "/users" users ])
    ]}
    Here ["/admin/invoices"] is a 404 for an admin, and not the page for all other
    paths. Anybody else is turned away, and does not learn whether it is there. The
    pattern ["/"] stands for [prefix] itself.

    A route outside of the scope has one of these paths only when its own pattern
    begins with [prefix], such as [Kirin.get "/admin/login" login], or is more
    specific than that: next to a scope for ["/:shop"], ["/about/us"] can still be a
    page of its own.

    A middleware can read the parameters of [prefix]. Those of the routes are not
    there when a path has none. So a middleware that needs one belongs into
    {!through}, or the parameter into [prefix].

    When a path is below the prefixes of two scopes, it belongs to the more specific
    one, as with patterns. Of two with the same [prefix], the first one gets what is
    not for one route.

    @raise Invalid_argument if [prefix] ends with a slash or a star. For routes
    without a common prefix there is {!through}. *)
val scope : string -> middleware list -> route list -> route list

(** [through middlewares routes] is [routes], each of which goes through
    [middlewares]. Other paths do not.

    [scope] and [through] apply their middlewares once, when they are called. What a
    middleware makes before it gets a request, such as the counters of a limiter, is
    there once for all these routes. *)
val through : middleware list -> route list -> route list

(** {1 The router} *)

(** [router routes] is a handler that finds the route for a request and runs its
    handler. Make it once, outside of the function that handles a request.

    [on_exception] makes the response to an exception of a handler or of a
    middleware of a group. An application can answer for exceptions of its own
    there, or tell somebody:
    {[
      let on_exception req exn backtrace =
        match exn with
        | Out_of_stock -> Kirin.problem `Conflict ~detail:"There is none left."
        | exn ->
          Alarm.ring exn;
          Kirin.Router.on_exception req exn backtrace
    ]}
    It gets the request that the router got, so {!Request.route} is known, but
    {!Request.param} is not. It is not called when the client has left.

    @raise Invalid_argument if two routes are for the same requests. It names all
    of them. Also if a route of {!Api} has not said what the parameters of its whole
    pattern are, or has named one that is not there. *)
val router :
  ?on_exception:(Request.t -> exn -> Printexc.raw_backtrace -> Response.t) ->
  route list ->
  handler

(** What happens without [on_exception]: the exception is written to the log, and
    the client gets a 500 that says nothing about it. *)
val on_exception : Request.t -> exn -> Printexc.raw_backtrace -> Response.t

(** {1 Looking at a route}

    For a list of all routes. The pattern has the prefixes of its scopes. *)

val meth : route -> Http.Method.t
val pattern : route -> string

(** {1 For {!Api}}

    No application needs these. *)

module Private : sig
  type segment =
    | Literal of string  (** Decoded. It is empty after a slash at the end. *)
    | Parameter of string

  (** The whole pattern, with the prefixes of its scopes. *)
  val segments : route -> segment list

  (** [describe operation route] is [route], which says this about itself. {!scope} and
      {!through} keep it, and it changes nothing in what the router does.
      @raise Invalid_argument if the pattern ends with a star. *)
  val describe : Operation.t -> route -> route

  val operation : route -> Operation.t option

  (** The routes that say something about themselves, in the same order.
      @raise Invalid_argument as {!router} does for the same list. *)
  val described : route list -> (route * Operation.t) list
end
