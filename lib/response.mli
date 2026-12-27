(* with module Calendar : sig val to_ics : 'a end *)
(** Response module - HTTP response construction.

    @since 1.0.0
    @status stable *)

(** What the function gets that produces a streamed body. *)
type streamed = Kirin_http.Response.streamed = {
  send : string -> unit;
      (** Sends the next bytes of the body, and returns when the operating
          system has taken them. *)
  await_turn : unit -> unit;
      (** Returns when the connection can use the next bytes. With HTTP/2 a hundred
          responses share one, and each of them would have its next bytes in the memory
          while the others are sent. So a function that takes them from somewhere else,
          such as a file, waits for its turn first, and gets and sends them at once then:
          only a few have their turn at the same time. It fails as [send] does, when
          the client does not want to go on. With HTTP/1.1 it is always its turn. *)
  stopping : unit Eio.Promise.t;
      (** Resolved when the server wants to stop. It waits until the function
          has returned: a body without an end has to end then. *)
  timers : Kirin_http.Timers.t option;
      (** The ones of the server. [None] when no server sends the body, but a
          test reads it. *)
}

(** What a protocol gets that a connection was upgraded to: see {!upgrade}. *)
type upgraded = Kirin_http.Response.upgraded = {
  flow : Eio.Flow.two_way_ty Eio.Resource.t;
      (** The connection. It starts with the first byte that the client sent
          after its request. *)
  stopping : unit Eio.Promise.t;
      (** Resolved when the server wants to stop. It waits until the protocol
          has ended. *)
  input : Kirin_http.Input.t;
      (** [flow] again, for a protocol that reads whole messages: they can be
          taken from the buffer. *)
  output : Kirin_http.Output.t;
      (** [flow] again, for a protocol that sends whole messages: they do not
          mix when several fibers send. *)
  timers : Kirin_http.Timers.t;  (** The ones of the server, to share its fiber. *)
  limits : Kirin_http.Limits.t;
}

(** Response body.

    [Stream { length; write }] is a body produced while it is sent: the
    server calls [write send]. Each [send chunk] returns once the client's
    connection took the chunk, so a writer never runs ahead of a slow client
    and holds one chunk at a time. Several fibers inside [write] may call
    [send]; the bytes of one call stay together. The body ends when [write]
    ends, and [send] raises [Invalid_argument] after that.

    The status and headers leave with the first [send]. [send ""] adds
    nothing to the body and sends them at once; a writer that may wait long
    for its first chunk, such as an event stream, starts with it.

    When [write] raises before its first [send], the client gets an error
    response instead. The middlewares have returned by then, so it has nothing
    from them, such as the headers of {!Cors}. Whoever wants these looks for
    what can fail before returning the response. After the first [send] the
    server logs the exception and closes the connection before the promised end
    of the body, or with HTTP/2 resets the stream. So the client sees a failed
    transfer instead of a short body that looks complete.

    A [send] that is cancelled, by a timeout around it for example, may leave
    a part of its chunk behind, and nothing can follow that. Every later
    [send] raises, and the body counts as failed even when [write] returns.
    To skip chunks for a slow client, choose before calling [send] what is
    still worth sending.

    When the client closes the connection, or gives up this request with HTTP/2,
    [write] is cancelled, usually within a second. When the client takes nothing
    for {!Kirin_http.Limits.t.write} seconds, [send] raises. Open files and
    subscriptions inside [write], in a switch or a [with_] function that releases
    them.

    [write] is not called when the response has no body: for a HEAD request
    and for the statuses 204 and 304.

    [length] is the number of bytes [write] will send, when that is known. It
    is sent as Content-Length. A [send] that would exceed it raises, and a
    writer that stops short of it counts as failed.

    [Upgrade run] is for the status 101: the client gets the head, and [run]
    the connection, see {!upgrade}.

    [Problem problem] is an error whose text is not written yet, see
    {!problem}. *)
type body =
  | String of string
  | Stream of { length : int option; write : streamed -> unit }
  | Upgrade of (upgraded -> unit)
  | Problem of Problem.t

(** Response type. *)
type t = {
  status : Http.Status.t;
  headers : Http.Header.t;
  body : body;
}

(** [make ?status ?headers body] creates a response. A name that is twice in [headers]
    gives two header fields.
    [body] is [`String s], or [`Stream write] for a streamed body of unknown
    length (see {!type-body}); {!stream} also takes a length. [`Problem p] is for
    a problem that is there already, otherwise there is {!problem}.

    Content-Length, Transfer-Encoding and Connection describe the bytes on
    the connection, not the response. The server derives them from the body
    it sends and drops the ones in [headers], with two exceptions:
    [Connection: close] closes the connection after this response, with HTTP/2
    after all that are running, and a Content-Length on an empty response to HEAD
    is sent as given, since only the handler knows the length GET would have. The
    server adds [Date], unless it is there.

    @raise Invalid_argument if a header name is empty or has a character other
    than letters, digits and [!#$%&'*+-.^_`|~], or if a value has a control
    character, such as a line break. The same holds for every function below
    that takes headers. Also if [status] is below 400 for a [`Problem]. *)
val make :
  ?status:Http.Status.t ->
  ?headers:(string * string) list ->
  [< `String of string | `Stream of (string -> unit) -> unit | `Problem of Problem.t ] ->
  t

(** [status t] returns the HTTP status. *)
val status : t -> Http.Status.t

(** [headers t] returns the response headers. *)
val headers : t -> Http.Header.t

(** [body t] returns the response body. *)
val body : t -> body

(** [body_to_string t] is the whole body as one string. For a streamed body
    it runs the writer and collects what it sends, so it does not return for
    a stream that never ends, and what the writer raises passes through. An
    upgrade has no body, and a problem is JSON. *)
val body_to_string : t -> string

(** [header name t] is the value of the header [name], and that of the last one if there are
    several. *)
val header : string -> t -> string option

(** [status_code t] returns the status as an integer. *)
val status_code : t -> int

(** [set_header name value t] is [t] with this one header [name], whatever it had
    before under that name. *)
val set_header : string -> string -> t -> t

(** [add_header name value t] is [t] with one more header [name], for the few that
    may be there several times, such as [Vary], [Link] and [Set-Cookie]. *)
val add_header : string -> string -> t -> t

(** [with_status status t] sets the HTTP status.
    @raise Invalid_argument if [t] is a {!problem} and [status] below 400. *)
val with_status : Http.Status.t -> t -> t

(** [text ?status body] creates a plain text response. *)
val text : ?status:Http.Status.t -> string -> t

(** [html text] is for a text that is HTML already: what a user has typed has to be escaped
    in it. {!page} and {!fragment} take what the functions of {!Html} make, and those escape
    it. [doctype] puts [<!DOCTYPE html>] in front. *)
val html : ?status:Http.Status.t -> ?doctype:bool -> string -> t

(** [page html] is a whole page: the doctype, and [html], which {!Html.html} has made. *)
val page : ?status:Http.Status.t -> Html.t -> t

(** [fragment html] is a part of a page, for a script such as htmx, which puts it into the
    page. It has no doctype, and [X-Robots-Tag: noindex]: who comes from a search engine
    should find the page, and not a part of it.

    The simplest is an address of its own for each part. A route that looks at the request
    to choose between the page and a part of it has to keep both out of the caches between
    the server and the browser. Most of these know a response by its address only, and
    would show the part to people who want the page. [Kirin_htmx.respond] is such a route
    with all that it needs. *)
val fragment : ?status:Http.Status.t -> Html.t -> t

(** [json value] is [value] for everybody who reads JSON. What a browser could take for HTML is
    written as an escape, [<] as [\u003c] for example: see {!Json.for_script}.
    @raise Yojson.Json_error for a number that JSON does not have, such as [`Float nan]. *)
val json : ?status:Http.Status.t -> Yojson.Safe.t -> t

(** [json_string text] is the same for a text that is JSON already. It is sent as it is. *)
val json_string : ?status:Http.Status.t -> string -> t

(** [data ~content_type bytes] is for everything without a function of its own, such as a
    picture, XML or a calendar:
    {[
      Response.data ~content_type:"text/calendar; charset=utf-8" (Calendar.to_ics games)
      |> Response.attachment "경기 일정.ics"
    ]}
    A text needs the [charset]: without it, browsers guess one. For what is written
    while it is sent there is {!stream}, and for a file {!Static.file}. *)
val data : ?status:Http.Status.t -> content_type:string -> string -> t

(** [empty status] creates an empty response with the given status. *)
val empty : Http.Status.t -> t

(** The ways to send a client to another address:

    - [`See_other] (303): it gets the address with GET, whatever it has done here.
    - [`Temporary_redirect] (307): it sends the same request again, over there, with
      its method and its body.
    - [`Permanent_redirect] (308): the same, for good. Browsers and search engines
      remember it, and browsers do not ask this server any more. {!set_header} with a
      [Cache-Control] can say for how long.
    - [`Found] (302) and [`Moved_permanently] (301) are older. A browser makes a GET of
      a POST, and repeats every other method: after a DELETE, the next page gets a
      DELETE, too. *)
type redirection =
  [ `See_other
  | `Temporary_redirect
  | `Permanent_redirect
  | `Found
  | `Moved_permanently ]

(** [redirection_of_int code] is for a number that another program has chosen, such as
    the one that renders a page. [None] when [code] is none of the five. *)
val redirection_of_int : int -> redirection option

(** [redirect address] sends the client to [address], which is a path of this site or a
    whole URL. The default is [`See_other], which is right after a form.

    What no address can contain, such as a space or [가], is percent-encoded. A [%] stays
    as it is, so nothing is encoded twice. *)
val redirect : ?status:redirection -> string -> t

(** [is_local target] is [true] if [target] is a path of this site: it starts with
    one [/], and has no backslash and no control character. Browsers read
    [//evil.example] and [/\evil.example] as addresses of another host. *)
val is_local : string -> bool

(** [redirect_local ~default target] leads to [target] if that {!is_local}, and to
    [default] if it is not, or is [None]. It is for an address that came with the
    request, such as the page that somebody wanted before they had to log in:

    {[ Response.redirect_local ~default:"/" (Request.query "next" req) ]}

    With {!redirect}, a link to [/login?next=https://evil.example] would lead
    people from this site to the other one. *)
val redirect_local : ?status:redirection -> default:string -> string option -> t

(** {1 Errors} *)

(** [problem status] says that something went wrong, with a [status] from 400. Its
    text is not written yet: the nearest {!Middleware.on_problem} around the
    handler writes it, and without one the server does, as JSON (RFC 9457) or as a
    small page for a browser. So a handler does not have to know how errors look,
    and all of them look the same.
    {[
      let seat req =
        match reserve (Kirin.param "id" req) with
        | Ok seat -> Kirin.json (seat_to_json seat)
        | Error `Taken ->
          Kirin.problem `Conflict ~detail:"Somebody else has this seat."
            ~members:[ ("free", `List (free_seats ())) ]
    ]}

    [title] is a few words for the kind of problem, by default those of the status,
    and [detail] what is wrong with this very request. The client sees them, so
    they are no place for the text of an exception. [kind] and [members] are for
    programs, see {!Problem.t}.

    It has [Cache-Control: no-store] until {!set_header} says something else.

    @raise Invalid_argument if [status] is below 400. *)
val problem :
  ?kind:string ->
  ?title:string ->
  ?detail:string ->
  ?members:(string * Yojson.Safe.t) list ->
  Http.Status.t ->
  t

(** [problem `Not_found] *)
val not_found : ?detail:string -> unit -> t

(** [problem `Bad_request] *)
val bad_request : ?detail:string -> unit -> t

(** [problem `Internal_server_error] *)
val server_error : ?detail:string -> unit -> t

(** {1 More} *)

(** [stream ?status ?headers ?length write] is a response whose body [write]
    produces while it is sent; see {!type-body}.
    @raise Invalid_argument if [length] is negative. *)
val stream :
  ?status:Http.Status.t ->
  ?headers:(string * string) list ->
  ?length:int ->
  ((string -> unit) -> unit) ->
  t

(** [stream_flow write] is {!stream} for code that writes to a sink of Eio, such
    as one that passes on what it reads from somewhere else:
    {[ Response.stream_flow (Eio.Flow.copy source) ]} *)
val stream_flow :
  ?status:Http.Status.t ->
  ?headers:(string * string) list ->
  ?length:int ->
  (Eio.Flow.sink_ty Eio.Resource.t -> unit) ->
  t

(** [attachment name t] makes browsers save the body of [t] as a file called
    [name], in any language, instead of showing it:
    {[ Response.stream write_rows |> Response.attachment "보고서.csv" ]}
    An error, a status of 400 and above, stays as it is, so that the user sees it.

    The name goes into a Content-Disposition field (RFC 6266), in place of the one
    that is there. A character that no file name can have becomes [_]. *)
val attachment : string -> t -> t

(** [upgrade ~protocol run] is a 101 response: the client asked to go on with
    [protocol] on this connection. [run] gets the connection after the head was
    sent, and the connection closes when [run] returns.
    {!Kirin_http.Limits.t.write} still applies to what [run] sends; for the time
    it waits for the client there is no limit.

    For WebSockets there is {!Websocket.upgrade}. *)
val upgrade :
  protocol:string ->
  ?headers:(string * string) list ->
  (upgraded -> unit) ->
  t

(** [to_http t] is what the server sends. [accept] is the Accept field of the
    request: it decides between HTML and JSON for a problem. *)
val to_http : ?accept:string -> t -> Kirin_http.Response.t
