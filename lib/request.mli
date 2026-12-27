(* with module Mailer : sig val welcome : 'a end *)
(** Request module - Incoming HTTP request representation and accessors.

    @since 1.0.0
    @status stable *)

(** What the parameters of the pattern stand for in the path. *)
type params = (string * string) list

(** What a request knows about the server that took it. See the functions
    {{!section:server}below}. *)
type server = {
  leaving : unit Eio.Promise.t;
  stopping : unit Eio.Promise.t;
  background : (unit -> unit) -> unit;
}

(** What a router keeps with a request, see {!Private}. *)
type routing

(** The domain of a server, for handlers that run in another one. *)
type home = {
  calls : Calls.t;
  hold_server : (unit -> unit) -> bool;
      (** [hold_server fn] calls [fn] in a fiber that the server waits for, as with
          {!background}, and says whether it does. After the end of the server nobody calls
          [fn]. [fn] raises nothing, unless it is cancelled. *)
  catch_up : unit -> unit;
      (** It returns when all that others have sent to this domain so far has begun. *)
}

type scheme = [ `Http | `Https ]

(** A request. Copies made by the [with_] functions share its body, whose bytes
    can be taken off the connection only once. *)
type t = private {
  meth : Http.Method.t;
  target : Kirin_http.Target.t;
  headers : Http.Header.t;
  body : Kirin_http.Body.t;
  peer : Eio.Net.Sockaddr.stream;
  client : Ip.t option;
  scheme : scheme option;
  host : string option;
  server : server;
  time : Kirin_http.Application.time;
  fork : 'a. (unit -> 'a) -> 'a Eio.Promise.or_exn;
  timers : Kirin_http.Timers.t option;
  home : home option;
  params : params;
  rest : string list;
  ctx : Hmap.t;
  routing : routing;
}

(** [make meth target] is a request that did not come over a connection, to call
    a handler in a test:
    {[ handler (Request.make `POST "/users?page=2" ~body:{|{"name":"a"}|}) ]}
    [peer] is on the loopback address unless given. Without [server] nothing ever
    stops, and {!background} returns when its function has, so that a test sees
    what it did.
    @raise Invalid_argument if the server would refuse [target]. *)
val make :
  ?peer:Eio.Net.Sockaddr.stream ->
  ?server:server ->
  ?headers:(string * string) list ->
  ?body:string ->
  Http.Method.t ->
  string ->
  t

(** The request that a connection has read, for the server. [exchange] is what the
    server has written down about it, and [home] is where the server is. *)
val of_connection :
  ?server:server -> ?exchange:Exchange.t -> ?home:home -> Kirin_http.Application.request -> t

(** [meth req] returns the HTTP method. *)
val meth : t -> Http.Method.t

(** [target req] is what the client asked for: the path, also in decoded
    segments, and the query string. *)
val target : t -> Kirin_http.Target.t

(** [path req] is the path as the client sent it, percent-encoded. *)
val path : t -> string

(** [uri req] is the path and the query as an [Uri.t]. It is made anew by each
    call. *)
val uri : t -> Uri.t

(** [headers req] returns all headers. *)
val headers : t -> Http.Header.t

(** [header name req] returns the value of header [name], if present. *)
val header : string -> t -> string option

(** {1:sender Who asks, and for which site}

    Behind a reverse proxy, all connections come from the proxy, and it decides
    what the server gets to see. {!Proxies.trust} makes the three functions below
    say what the proxy knows. *)

(** [client req] is the address that [req] came from, and [None] when it came over
    a Unix socket. *)
val client : t -> Ip.t option

(** [scheme req] is what the client used, and [None] when nobody has said it. Without
    TLS a server knows only that the connection to itself is not encrypted: there may be
    a proxy in front of it that ends TLS, see {!Proxies.trust}. For a proxy that is named
    there, only what it says counts, and not how it is connected to the server. *)
val scheme : t -> scheme option

(** [host req] is the host that the client asked for, with the port when it is not
    the usual one. Only a client of HTTP/1.0 may leave it out.

    The client chooses it, and can send any. Do not write it into a link that
    somebody else gets to see, such as the one in a mail for a lost password. *)
val host : t -> string option

(** [peer req] is the address of the connection itself. *)
val peer : t -> Eio.Net.Sockaddr.stream

(** [id req] tells [req] from all other requests. Each line of the log that is written
    while [req] is served says it, and so does the response, as [X-Request-Id]. It is
    random, unless {!Proxies.trust} has taken the one that a proxy has given to it. *)
val id : t -> string

(** [sent_by ?client ?scheme ?host ?id req] is [req] as if it had come from there. For
    {!Proxies.trust}, and for tests. A new [id] is that of all copies of [req].
    @raise Invalid_argument if [id] is none that {!Proxies.trust} would take. *)
val sent_by : ?client:Ip.t -> ?scheme:scheme -> ?host:string -> ?id:string -> t -> t

(** {1 Body}

    When a body cannot be read, the functions below raise
    {!Kirin_http.Body.Failed}. A handler does not have to catch it: the server
    then answers 413 for a body that is too long, 408 for one that does not
    arrive, and 400 for one that is malformed or cut short. *)

(** [body req] reads the entire body as a string and keeps it for later calls.
    @raise Invalid_argument if a part was read through {!body_source}. *)
val body : t -> string

(** [body_source req] reads the body as it arrives, without keeping it. *)
val body_source : t -> Eio.Flow.source_ty Eio.Resource.t

(** [set_body_limit n req] allows a body of [n] bytes for this request, instead
    of what {!Kirin_http.Limits.t.body_size} says. It has to come before the
    body is read. *)
val set_body_limit : int -> t -> unit

(** {1 Time} *)

(** [set_time_limit seconds req] gives the handler [seconds] from now for its
    response, instead of what {!Kirin_http.Limits.t.handler} has left. For a
    whole route there is {!Middleware.time_limit}.
    @raise Invalid_argument in another domain than that of the handler. *)
val set_time_limit : float -> t -> unit

(** {1:server The server} *)

(** [background req fn] runs [fn] in a fiber that does not end with the request.
    It starts at once, and goes on when the client has its response or has left:
    {[
      let sign_up mailer req =
        let user = create_user req in
        Kirin.Request.background req (fun () -> Mailer.welcome mailer user);
        Kirin.redirect "/welcome"
    ]}
    An exception of [fn] is logged. A server that stops waits for [fn] as long as
    for a request, see {!Server.config}, and cancels it then. Nothing limits how
    many of them run at the same time.

    Call it in the domain of the handler; [fn] runs there too. *)
val background : t -> (unit -> unit) -> unit

(** [fork req fn] runs [fn] in a fiber that goes on when the handler has
    returned, but not longer than the request. It has no time limit:
    {[
      let report = Kirin.Request.fork req (fun () -> build_report ()) in
      Kirin.stream (fun send ->
        send "One moment";
        send (Eio.Promise.await_exn report))
    ]}
    It is cancelled when the response has been sent, and when the client leaves.
    What [fn] raises is in the promise, and nowhere else.

    With HTTP/1.1 the next request on the connection has to wait until [fn] has ended,
    and with HTTP/2 there is room for one request less. So [fn] has to end soon after it
    is cancelled. Work that has to be finished belongs into {!background}.

    For a request of {!make} there is no connection to go on with: [fn] has run
    when [fork] returns. *)
val fork : t -> (unit -> 'a) -> 'a Eio.Promise.or_exn

(** [timers req] are those of the server, to wait for something no longer than so
    many seconds. [None] for a request of {!make}. *)
val timers : t -> Kirin_http.Timers.t option

(** [stopping req] is resolved when the server takes no new clients any more and
    waits for its requests to end. A handler that waits for news should answer
    then:
    {[
      Eio.Fiber.first
        (fun () -> await_news ())
        (fun () -> Eio.Promise.await (Kirin.Request.stopping req); no_news ())
    ]} *)
val stopping : t -> unit Eio.Promise.t

(** [server_is_leaving req] is [true] from the moment when the server was told to
    stop. It may still take new clients for a while, see {!Server.config}. *)
val server_is_leaving : t -> bool

(** {1 The route} *)

(** [param name req] is what [:name] in the pattern of the route stands for:
    ["a b"] for ["/files/:name"] and the path ["/files/a%20b"]. It is never
    empty, but it can be any text, also one with a slash (["%2F"]).
    @raise No_parameter if the pattern has no [:name]. *)
val param : string -> t -> string

(** A handler that asks for a parameter which its route does not have is wrong, and
    the answer is a 500. But the middlewares of a {!Router.scope} also get requests
    without a route, which have the parameters of the prefix only. The answer for one
    that asks for more is then the 404 that the request gets anyway. *)
exception No_parameter of { name : string; route : string option }

(** [rest req] is what the star at the end of the pattern stands for, one text
    for each segment: [["css"; "a b.css"]] for ["/assets/*"] and the path
    ["/assets/css/a%20b.css"]. None of them is ["."] or [".."], but one can have a
    slash (["%2F"]): look at each before you put a file name together. *)
val rest : t -> string list

(** [route req] is the pattern of the route that {!Router.router} has found for
    [req], such as ["/users/:id"], and [None] when it has found none. A
    middleware around the router sees it when the handler has returned: a
    counter for each route needs a name that is the same for all users. *)
val route : t -> string option

(** {1 The query} *)

(** [query name req] is the first value sent under [name] in the query string,
    or [None] if the name was not sent. [?a] and [?a=] both send [""].

    {!query}, {!query_all} and {!query_fields} all read the query string with
    {!Urlencoded.fields}, for which every text is valid. Only {!query_fields}
    has an error: it returns all fields, so it limits their number. *)
val query : string -> t -> string option

(** [query_all name req] is every value sent under [name], in the order sent:
    [["1"; "2"]] for [a] in [?a=1&b=3&a=2], and [[]] if the name was not sent.
    A value with a comma in it is one value. *)
val query_all : string -> t -> string list

(** [query_fields req] is {!Urlencoded.parse} of the query string: every
    parameter in order, a repeated name once per value. *)
val query_fields : t -> ((string * string) list, Urlencoded.error) result

(** {1 Copies} *)

(** [with_meth meth req] is [req] with another method, to answer a HEAD with
    the handler of GET for example. *)
val with_meth : Http.Method.t -> t -> t

(** [with_headers headers req] is [req] with other headers, for a middleware that
    changes what the handler sees. *)
val with_headers : Http.Header.t -> t -> t

(** [with_params params req] is [req] with other parameters, to call a handler
    without a router in a test. *)
val with_params : params -> t -> t

(** [ctx req] returns the middleware context map. *)
val ctx : t -> Hmap.t

(** [with_ctx ctx req] returns a copy of [req] with a new context map. *)
val with_ctx : Hmap.t -> t -> t

(** {1 Parsing} *)

(** [json_body req] is {!Json.parse} of the request body: strict JSON, nested
    at most {!Json.default_max_depth} deep. It does not look at the
    Content-Type. *)
val json_body : t -> (Yojson.Safe.t, Json.error) result

(** [form_body req] is {!Urlencoded.parse} of the request body: the fields of
    an HTML form in order, a repeated name once per value. It does not look at
    the Content-Type; for a form with files see {!Multipart}. *)
val form_body : t -> ((string * string) list, Urlencoded.error) result

(** [content_type req] returns the Content-Type header, if present. *)
val content_type : t -> string option

(** [media_type req] is the Content-Type in lower case and without its parameters:
    ["application/json"] for [Application/JSON; charset=utf-8]. *)
val media_type : t -> string option

(** [is_json req] is [true] when {!media_type} is [application/json], or a type that ends
    in [+json]. Forms do not have these types, and a browser asks this server before a
    page of another site may send one. *)
val is_json : t -> bool

(** {1 What the client can use} *)

(** [preferred media_types req] is the one of [media_types] that the client wants most, as
    its header Accept says, and [None] when it can use none of them:
    {[
      let user req =
        let user = find_user req in
        match Request.preferred [ "text/html"; "text/vcard" ] req with
        | Some "text/vcard" ->
          Response.data ~content_type:"text/vcard; charset=utf-8" (vcard_of user)
          |> Response.add_header "vary" "accept"
        | Some _ -> Response.html (page_of user) |> Response.add_header "vary" "accept"
        | None -> Response.problem `Not_acceptable
    ]}
    Of several that it wants equally, the client gets the one that it names, and not only
    as [text/*] or [*/*]. Then what it names first counts, and then what stands first in
    [media_types]. A client without this header takes anything.

    [Vary] tells caches that the answer depends on the header. *)
val preferred : string list -> t -> string option

(** {1 For the router}

    No application needs these. *)

module Private : sig
  (** [passed_on req] is [req] when a proxy has opened the connection. So that has TLS or
      not, and it says nothing about who has asked the proxy. *)
  val passed_on : t -> t

  (** [within_its_time fn req] is [Ok (fn req)], or [Error `Timeout] when [fn] was
      not done in the time that was left and was cancelled. *)
  val within_its_time : (t -> 'a) -> t -> ('a, [ `Timeout ]) result

  (** [on_route ~pattern ~params ~rest req] is [req] for the handler of a route.
      {!route} is [pattern] for all copies of [req] from now on. *)
  val on_route : pattern:string option -> params:params -> rest:string list -> t -> t

  (** What the middlewares of a scope go on to. They are applied once, before there
      is a request, so the request has to know its way.
      @raise Invalid_argument from [next req] when a middleware has made [req]
      itself. *)
  val next : t -> t -> Response.t

  val with_next : (t -> Response.t) -> t -> t

  (** What the innermost router was given for exceptions. *)
  val on_exception : t -> (exn -> Printexc.raw_backtrace -> Response.t) option

  (** [with_on_exception fn req] gives [fn] always this [req]. Which middleware asks
      first is nothing that an application should notice. *)
  val with_on_exception : (t -> exn -> Printexc.raw_backtrace -> Response.t) -> t -> t

  (** [moved ~sw ~to_:owner ~timers req] is [req] for a handler in the domain of [owner],
      when its body has been read. [timers] are those of this domain, and what the handler
      gives to {!background} and {!fork} runs in [sw]. An [on_exception] that [req] has
      already stays where it is. Nothing of a request of {!make} belongs to a domain, so that
      one is not changed. *)
  val moved :
    sw:Eio.Switch.t -> to_:Calls.t -> timers:Kirin_http.Timers.t option -> t -> t

  (** [catch_up req] is for whoever has sent [req] on to another domain, and passes the
      response back. What the handler there has given to {!background} is held then, so the
      server waits for it, however soon the response arrives. *)
  val catch_up : t -> unit

  (** An exception that is on its way out, and the response that the client will get
      for it. All copies of [req] share it. *)
  val failure : t -> (exn * Response.t) option

  val set_failure : (exn * Response.t) option -> t -> unit
end
