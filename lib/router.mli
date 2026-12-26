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
    - An exception of a handler becomes a 500, a body that cannot be read a 400,
      408 or 413, and a handler that takes too long a 504.

    The errors are {{!Response.problem}problems}, and all of these answers go
    through the middlewares around the router. So a page from another site can see
    that it was a 500, and the log has it too.

    @since 1.0.0
    @status stable *)

type handler = Request.t -> Response.t
type middleware = handler -> handler

(** A method, a pattern and a handler. *)
type route

(** {1 Routes}

    @raise Invalid_argument if no path can fit the pattern, and for one that says
    something else than it seems to: without a slash at the beginning, with a star
    in the middle, with [?], [#] or [%], with a parameter that is only a part of a
    segment, or with two parameters of the same name. *)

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
    [routes]. Everything below [prefix] goes through [middlewares], the first one
    outermost, also a path that has no route:
    {[
      Kirin.scope "/admin" [ only_for_admins ]
        [ Kirin.get "/" dashboard; Kirin.get "/users" users ]
    ]}
    Here nobody else learns whether there is an ["/admin/invoices"]. The pattern
    ["/"] stands for [prefix] itself.

    A middleware can read the parameters of [prefix]. Of two scopes with the same
    [prefix], the first one gets the paths without a route.

    @raise Invalid_argument if [prefix] ends with a slash or a star. For routes
    without a common prefix there is {!through}. *)
val scope : string -> middleware list -> route list -> route list

(** [through middlewares routes] is [routes], each of which goes through
    [middlewares]. Other paths do not. *)
val through : middleware list -> route list -> route list

(** {1 The router} *)

(** [router routes] is a handler that finds the route for a request and runs its
    handler. Make it once, outside of the function that handles a request.

    [on_exception] gives the response when a handler or a middleware of a group
    has raised. An application can answer for exceptions of its own there, or tell
    somebody:
    {[
      let on_exception req exn backtrace =
        match exn with
        | Out_of_stock -> Kirin.problem `Conflict ~detail:"There is none left."
        | exn ->
          Alarm.ring exn;
          Kirin.Router.on_exception req exn backtrace
    ]}
    It is not called when the client has left.

    @raise Invalid_argument if two routes are for the same requests. It names all
    of them. *)
val router :
  ?on_exception:(Request.t -> exn -> Printexc.raw_backtrace -> Response.t) ->
  route list ->
  handler

(** What {!router} does without [on_exception]: it writes the exception to the
    log. The client gets a 500 that says nothing about it. *)
val on_exception : Request.t -> exn -> Printexc.raw_backtrace -> Response.t

(** {1 Looking at a route}

    For a list of all routes. The pattern has the prefixes of its scopes. *)

val meth : route -> Http.Method.t
val pattern : route -> string
