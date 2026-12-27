(** One connection, from its first byte to its last one. *)

(** What the connections of one domain share. *)
type shared

(** [share ~sw ~limits ~load ~leaving ~clock ~mono_clock ~http2 for_request] is for
    connections that run in the domain of [sw]. All domains of a server have the same
    [load].

    [for_request ~peer serve] is called for each request, when its first byte is
    there, and has to call [serve application] once. Everything for this request
    runs inside of that call, the functions of its response too. So a variable that
    [Eio.Fiber.with_binding] sets around it is there for all of them.

    [leaving] is resolved when the server will stop soon. It goes on serving, but
    each connection ends with its next response, which says so: a client that
    knows does not send a request into a connection that is being closed. With HTTP/2
    that is GOAWAY, and the requests on their way are served.

    [secure] is for TLS.

    With [http2] a client can speak HTTP/2 as well as HTTP/1.1. With TLS both sides agree on
    one of them. Without, the first bytes tell which one it is, and only a client that
    has heard of it from somebody else begins with HTTP/2 (RFC 9113 §3.3). *)
val share :
  sw:Eio.Switch.t ->
  limits:Limits.t ->
  load:Load.t ->
  leaving:unit Eio.Promise.t ->
  clock:_ Eio.Time.clock ->
  mono_clock:_ Eio.Time.Mono.t ->
  ?secure:Secure.t ->
  http2:bool ->
  (peer:Eio.Net.Sockaddr.stream -> (Application.t -> unit) -> unit) ->
  shared

(** [serve shared ~peer ~reset flow] serves the client at the other end of [flow]
    until one side ends the connection. The caller closes [flow] afterwards.
    [reset] is called when that would make a cut response look complete, and has
    to prevent it. It must not wait.

    With TLS the client has {!Limits.t.head} seconds to agree. The result says why that
    has failed, and then there was no request. A client that speaks HTTP without TLS gets a
    response that says what is wrong. *)
val serve :
  shared ->
  peer:Eio.Net.Sockaddr.stream ->
  reset:(unit -> unit) ->
  _ Eio.Flow.two_way ->
  (unit, Secure.failure) result

(** [finish shared] is for a server that stops. A connection between two
    requests ends at once, and one that is working on requests after their
    responses. A new connection still has {!Limits.t.close} seconds to begin its
    first request, or with HTTP/2 its first requests. *)
val finish : shared -> unit
