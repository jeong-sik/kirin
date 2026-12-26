(** Response module - HTTP response construction.

    @since 1.0.0
    @status stable *)

(** What the function gets that produces a streamed body. *)
type streamed = Kirin_http.Response.streamed = {
  send : string -> unit;
      (** Sends the next bytes of the body, and returns when the operating
          system has taken them. *)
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
    response, as if the handler had raised. After that the server logs the
    exception and closes the connection before the promised end of the body, so
    the client sees a failed transfer instead of a short body that looks
    complete.

    A [send] that is cancelled, by a timeout around it for example, may leave
    a part of its chunk behind, and nothing can follow that. Every later
    [send] raises, and the body counts as failed even when [write] returns.
    To skip chunks for a slow client, choose before calling [send] what is
    still worth sending.

    When the client closes the connection, [write] is cancelled, usually within
    a second. When the client takes nothing for {!Kirin_http.Limits.t.write}
    seconds, [send] raises. Open files and subscriptions inside [write], in a
    switch or a [with_] function that releases them.

    [write] is not called when the response has no body: for a HEAD request
    and for the statuses 204 and 304.

    [length] is the number of bytes [write] will send, when that is known. It
    is sent as Content-Length. A [send] that would exceed it raises, and a
    writer that stops short of it counts as failed.

    [Upgrade run] is for the status 101: the client gets the head, and [run]
    the connection, see {!upgrade}. *)
type body = Kirin_http.Response.body =
  | String of string
  | Stream of { length : int option; write : streamed -> unit }
  | Upgrade of (upgraded -> unit)

(** Response type. *)
type t = Kirin_http.Response.t = {
  status : Http.Status.t;
  headers : Http.Header.t;
  body : body;
}

(** [make ?status ?headers body] creates a response.
    [body] is [`String s], or [`Stream write] for a streamed body of unknown
    length (see {!type-body}); {!stream} also takes a length.

    Content-Length, Transfer-Encoding and Connection describe the bytes on
    the connection, not the response. The server derives them from the body
    it sends and drops the ones in [headers], with two exceptions:
    [Connection: close] closes the connection after this response, and a
    Content-Length on an empty response to HEAD is sent as given, since only
    the handler knows the length GET would have. The server adds [Date], unless
    it is there.

    @raise Invalid_argument if a header name is empty or has a character other
    than letters, digits and [!#$%&'*+-.^_`|~], or if a value has a control
    character, such as a line break. The same holds for every function below
    that takes headers. *)
val make :
  ?status:Http.Status.t ->
  ?headers:Http.Header.t ->
  [< `String of string | `Stream of (string -> unit) -> unit ] ->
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
    upgrade has no body. *)
val body_to_string : t -> string

(** [header name t] returns the value of header [name]. *)
val header : string -> t -> string option

(** [status_code t] returns the status as an integer. *)
val status_code : t -> int

(** [with_header name value t] adds a header to the response. *)
val with_header : string -> string -> t -> t

(** [with_headers hs t] adds multiple headers as [(name, value)] pairs. *)
val with_headers : (string * string) list -> t -> t

(** [with_status status t] sets the HTTP status. *)
val with_status : Http.Status.t -> t -> t

(** [text ?status body] creates a plain text response. *)
val text : ?status:Http.Status.t -> string -> t

(** [html ?status ?doctype body] creates an HTML response.
    If [doctype] is [true], prepends the DOCTYPE declaration. *)
val html : ?status:Http.Status.t -> ?doctype:bool -> string -> t

(** [json ?status body] creates a JSON response from a Yojson value. *)
val json : ?status:Http.Status.t -> Yojson.Safe.t -> t

(** [json_string ?status body] creates a JSON response from a pre-serialized string. *)
val json_string : ?status:Http.Status.t -> string -> t

(** [empty status] creates an empty response with the given status. *)
val empty : Http.Status.t -> t

(** [redirect ?status location] creates a redirect response (default 302). *)
val redirect : ?status:Http.Status.t -> string -> t

(** [redirect_permanent location] creates a 301 redirect. *)
val redirect_permanent : string -> t

(** [not_found ?body ()] creates a 404 response. *)
val not_found : ?body:string -> unit -> t

(** [bad_request ?body ()] creates a 400 response. *)
val bad_request : ?body:string -> unit -> t

(** [server_error ?body ()] creates a 500 response. *)
val server_error : ?body:string -> unit -> t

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

(** [htmx ?status ?target ?swap body] creates an HTMX response with optional swap headers. *)
val htmx : ?status:Http.Status.t -> ?target:string -> ?swap:string -> string -> t
