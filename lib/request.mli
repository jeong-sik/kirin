(** Request module - Incoming HTTP request representation and accessors.

    @since 1.0.0
    @status stable *)

(** Path parameters extracted from route matching. *)
type params = (string * string) list

(** A request. Copies made by the [with_] functions share its body, whose bytes
    can be taken off the connection only once. *)
type t = private {
  meth : Http.Method.t;
  target : Kirin_http.Target.t;
  headers : Http.Header.t;
  body : Kirin_http.Body.t;
  peer : Eio.Net.Sockaddr.stream;
  set_time_limit : float -> unit;
  fork : 'a. (unit -> 'a) -> 'a Eio.Promise.or_exn;
  timers : Kirin_http.Timers.t option;
  params : params;
  ctx : Hmap.t;
}

(** [make meth target] is a request that did not come over a connection, to call
    a handler in a test:
    {[ handler (Request.make `POST "/users?page=2" ~body:{|{"name":"a"}|}) ]}
    [peer] is on the loopback address unless given.
    @raise Invalid_argument if the server would refuse [target]. *)
val make :
  ?peer:Eio.Net.Sockaddr.stream ->
  ?headers:(string * string) list ->
  ?body:string ->
  Http.Method.t ->
  string ->
  t

(** The request that a connection has read, for the server. *)
val of_connection : Kirin_http.Connection.request -> t

(** [peer req] is the address of the connection [req] arrived on.  Behind
    a reverse proxy this is the proxy, not the client; see
    {!Ratelimit.get_client_id}. *)
val peer : t -> Eio.Net.Sockaddr.stream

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

(** [set_time_limit seconds req] gives the handler [seconds] from now for its
    response, instead of what {!Kirin_http.Limits.t.handler} has left. *)
val set_time_limit : float -> t -> unit

(** [fork fn req] runs [fn] in a fiber that goes on when the handler has
    returned, and has no time limit:
    {[
      let report = Request.fork (fun () -> build_report ()) req in
      Response.stream (fun send -> send "One moment"; send (Eio.Promise.await_exn report))
    ]}
    It is cancelled when the response has been sent, and when the client leaves.
    What [fn] raises is in the promise, and nowhere else.

    The next request on the connection has to wait until [fn] has ended. So [fn] has
    to end soon after it is cancelled: work that has to be finished, such as one in
    [Eio.Cancel.protect], belongs into a switch of the application.

    For a request of {!make} there is no connection to go on with: [fn] has run
    when [fork] returns. *)
val fork : (unit -> 'a) -> t -> 'a Eio.Promise.or_exn

(** The timers of the server, to wait for something no longer than so many
    seconds. [None] for a request of {!make}. *)
val timers : t -> Kirin_http.Timers.t option

(** {1 Parameters} *)

(** [param name req] returns the path parameter [name], if present. *)
val param : string -> t -> string option

(** [param_exn name req] returns the path parameter [name].
    Raises [Failure] if [name] is not found. *)
val param_exn : string -> t -> string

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

(** [with_params params req] returns a copy of [req] with new path parameters. *)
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

(** [is_json req] returns [true] if the Content-Type indicates JSON. *)
val is_json : t -> bool
