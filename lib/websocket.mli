(** WebSocket connections (RFC 6455).

    {[
      let echo req =
        Websocket.upgrade req (fun ws ->
          Websocket.iter (Websocket.send ws) ws)

      let routes = Router.router [ Router.get "/echo" echo ]
    ]}

    [upgrade] is the last step of a handler. What comes before it is ordinary
    code that may answer something else, such as a 401. The function runs after
    the handler and its middlewares have returned, so what it needs from them, a
    database connection for example, it has to take for itself.

    A connection that sends on its own account, while it listens to the client,
    runs both in fibers:
    {[
      let prices req =
        Websocket.upgrade req (fun ws ->
          Eio.Fiber.first
            (fun () -> Websocket.iter (fun message -> change_filter message) ws)
            (fun () ->
              while true do
                Websocket.send ws (Text (next_price ()))
              done))
    ]}
    Even if the client has nothing to say, listen to it, with [iter ignore ws].
    When about [max_message] bytes wait for {!receive}, the server reads no
    further. Then it finds neither pings nor the end of the connection.

    {2 What happens by itself}

    - Pings of the client are answered, also while the function is busy.
    - An idle connection gets pings, so that proxies keep it open. A client that
      does not answer is gone, and the connection ends.
    - When the function returns, the client is told that the connection is
      closed. When it raises, the client gets the code 1011 and the log the
      exception.
    - When the server stops, the client gets the code 1001, and {!receive}
      returns [None].

    {2 The end}

    A connection ends when the client closes it, when it breaks, when the server
    stops, or with {!close}. After that {!receive} still returns the messages
    that wait, then [None], and {!send} raises {!Closed}. The function may finish
    what it is doing, and the client does not wait for that. It is cancelled if
    it still runs {!Kirin_http.Limits.t.handler} seconds later.

    A client that closes the connection still gets the answers to what it had
    sent before. For it, the connection is closed when {!receive} has returned
    [None], in whatever fiber, and at the latest after
    {!Kirin_http.Limits.t.close} seconds.

    {2 Several connections}

    A connection belongs to the domain that serves it, and a server can have
    several. Fibers of that domain may share it. In another one {!send},
    {!receive} and {!close} raise [Invalid_argument].

    A function that sends to other connections, one after another, waits for the
    slowest of them. Let every connection send for itself what is published in a
    {!Hub}: its documentation has a chat room as an example.

    An open connection counts in [max_connections] and in [max_requests] of the server. When
    there are as many as that, nobody else gets an answer.

    Compression (permessage-deflate) is not supported.

    @since 3.0.0 *)

(** A connection, seen from the server. *)
type t

type message =
  | Text of string  (** UTF-8 *)
  | Binary of string

(** {1 The handshake} *)

(** Which web pages may connect. A browser sends the cookies of its user along
    with the handshake, whatever page asks for it, and does not apply the
    same-origin policy. So a server that knows its users by a cookie has to look
    at the page. Clients other than browsers send no origin, and are not
    refused.

    - [`Same_host]: pages from the host and port that the request was sent to, see
      {!Request.host}. A proxy in front of the server has to pass on the Host
      field, or {!Proxies.trust} has to know which other field it writes. A page
      that came over plain HTTP may connect to a server that speaks TLS: behind a
      proxy, the server does not know what it speaks.
    - [`Only origins]: pages from these, such as ["https://example.com"], with
      the port if it is not the usual one. ["null"] are pages without an origin
      of their own.
    - [`Any]: every page. *)
type origins = [ `Same_host | `Only of string list | `Any ]

(** [upgrade req run] is the response that turns the connection of [req] into a
    WebSocket connection, and then calls [run] with it.

    When [req] does not ask for one, or not correctly, [run] is not called and
    the response is a {!Response.problem} that says why: 426 without a WebSocket handshake or for another
    version than 13, 400 for a malformed key or list of subprotocols, 403 for a
    page that [origins] does not allow.

    @param origins the default is [`Same_host].
    @param protocols the subprotocols that the server speaks, the preferred one
    first. {!protocol} says which one the client speaks too.
    @param max_message the longest message in bytes (default: 1 MiB); a longer
    one ends the connection with the code 1009. About as much waits for
    {!receive} before the server stops reading. In the worst case a connection
    takes four times as much memory; an idle one takes about 25 KB.
    @param ping_every seconds between two pings (default: 30). A client that has
    sent nothing until the next one is due is gone. [infinity]: no pings.
    @raise Invalid_argument if [max_message] or [ping_every] is not positive, a
    protocol is not a token, or one of [`Only] is not an origin; the address of a
    page, with a slash at the end, is none. *)
val upgrade :
  ?origins:origins ->
  ?protocols:string list ->
  ?max_message:int ->
  ?ping_every:float ->
  Request.t ->
  (t -> unit) ->
  Response.t

(** [protocol ws] is the subprotocol that both sides speak. [None] when the
    client asked for none, or for none of [protocols]; browsers close the
    connection in the second case. *)
val protocol : t -> string option

(** {1 Messages} *)

(** [receive ws] waits for the next message. [None] is the end of the
    connection. Several fibers may wait; each message goes to one of them. *)
val receive : t -> message option

(** [iter fn ws] calls [fn] with each message until the connection ends. The
    next message waits until [fn] has returned. *)
val iter : (message -> unit) -> t -> unit

(** This connection has ended. A function does not have to catch the end of its
    own connection: when it ends with this exception, it has ended normally. The
    end of another one is an exception like any other. *)
exception Closed of t

(** [send ws message] sends one message. It returns when the operating system
    has taken it, so a loop that sends is as slow as the client. Messages of
    several fibers do not mix.

    When [send] is cancelled, by a timeout for example, the client gets the whole
    message or nothing of it, and the connection goes on.

    @raise Closed when the connection has ended, or ends because the client takes
    less than 64 KiB in {!Kirin_http.Limits.t.write} seconds.
    @raise Invalid_argument if a [Text] is not UTF-8. A browser would close the
    connection. *)
val send : t -> message -> unit

(** [close ws] tells the client that this is the end, after the message that
    another fiber may be sending. It returns at once. The client has
    {!Kirin_http.Limits.t.close} seconds to answer. It does nothing when the
    connection has ended.

    @param code why (default: 1000, a normal end); 4000 to 4999 are free for
    applications.
    @param reason a text for the log of the client. What does not fit into 123
    bytes of UTF-8 is cut off.
    @raise Invalid_argument if [code] may not be sent, such as 1006. *)
val close : ?code:int -> ?reason:string -> t -> unit
