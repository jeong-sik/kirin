(** Response module - HTTP response construction.

    @since 1.0.0
    @status stable *)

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

    When [write] raises, the server logs the exception and closes the
    connection before the promised end of the body, so the client sees a
    failed transfer instead of a short body that looks complete. An HTTP/1.0
    client can tell only when [length] is given: without it, a complete body
    ends with the connection too.

    A [send] that is cancelled, by a timeout around it for example, may leave
    a part of its chunk behind, and nothing can follow that. Every later
    [send] raises, and the body counts as failed even when [write] returns.
    To skip chunks for a slow client, choose before calling [send] what is
    still worth sending.

    When the client closes the connection, or takes nothing for
    [Server.config.write_timeout] seconds, [write] is cancelled. Open files
    and subscriptions inside [write], in a switch or a [with_] function that
    releases them. A closed connection is noticed only by the next [send]
    while part of the request body is still unread, and when the client has
    sent more than 64 KiB after the request.

    [write] is not called when the response has no body: for a HEAD request
    and for the statuses 1xx, 204 and 304.

    [length] is the number of bytes [write] will send, when that is known. It
    is sent as Content-Length. A [send] that would exceed it raises, and a
    writer that stops short of it counts as failed. *)
type body =
  | String of string
  | Stream of { length : int option; write : (string -> unit) -> unit }

(** Response type. *)
type t = {
  status : Http.Status.t;
  headers : Http.Header.t;
  body : body;
}

(** [make ?status ?headers body] creates a response.
    [body] is [`String s], or [`Stream write] for a streamed body of unknown
    length (see {!type-body}); {!stream} also takes a length.

    Content-Length, Transfer-Encoding and Connection describe the bytes on
    the connection, not the response. The server derives them from the body
    it sends and drops the ones in [headers], with three exceptions:
    [Connection: close] closes the connection after this response, the
    Connection of a 101 is sent as given, since it belongs to the upgrade,
    and so is a Content-Length on an empty response to HEAD, since only the
    handler knows the length GET would have.
    @raise Invalid_argument if a header name or value contains CR, LF or NUL. *)
val make :
  ?status:Http.Status.t ->
  ?headers:Http.Header.t ->
  [< `String of string | `Stream of (string -> unit) -> unit ] ->
  t

(** [unsafe_header_name headers] is the name of the first header whose name
    or value contains CR, LF or NUL, or [None]. Such a byte ends the header
    line early, and the rest of the value is read as another header. The
    constructors above refuse these headers; the server checks every
    response with this before writing it, since [t] can also be built or
    updated directly. *)
val unsafe_header_name : Http.Header.t -> string option

(** [status t] returns the HTTP status. *)
val status : t -> Http.Status.t

(** [headers t] returns the response headers. *)
val headers : t -> Http.Header.t

(** [body t] returns the response body. *)
val body : t -> body

(** [body_to_string t] is the whole body as one string. For a streamed body
    it runs the writer and collects what it sends, so it does not return for
    a stream that never ends, and what the writer raises passes through. *)
val body_to_string : t -> string

(** [header name t] returns the value of header [name]. *)
val header : string -> t -> string option

(** [status_code t] returns the status as an integer. *)
val status_code : t -> int

(** [with_header name value t] adds a header to the response.
    @raise Invalid_argument if [name] or [value] contains CR, LF or NUL. *)
val with_header : string -> string -> t -> t

(** [with_headers hs t] adds multiple headers as [(name, value)] pairs.
    @raise Invalid_argument if a name or value contains CR, LF or NUL. *)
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

(** [redirect ?status location] creates a redirect response (default 302).
    @raise Invalid_argument if [location] contains CR, LF or NUL. *)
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
    @raise Invalid_argument if a header name or value contains CR, LF or NUL,
    or if [length] is negative. *)
val stream :
  ?status:Http.Status.t ->
  ?headers:(string * string) list ->
  ?length:int ->
  ((string -> unit) -> unit) ->
  t

(** [htmx ?status ?target ?swap body] creates an HTMX response with optional swap headers.
    @raise Invalid_argument if [target] or [swap] contains CR, LF or NUL. *)
val htmx : ?status:Http.Status.t -> ?target:string -> ?swap:string -> string -> t
