(** One connection, from its first byte to its last one. *)

(** What the connections of one domain share. *)
type shared

(** [share ~sw ~limits ~leaving ~clock ~mono_clock for_request] is for
    connections that run in the domain of [sw].

    [for_request ~peer serve] is called for each request, when its first byte is
    there, and has to call [serve application] once. Everything for this request
    runs inside of that call, the functions of its response too. So a variable that
    [Eio.Fiber.with_binding] sets around it is there for all of them.

    [leaving] is resolved when the server will stop soon. It goes on serving, but
    each connection ends with its next response, which says so: a client that
    knows does not send a request into a connection that is being closed. With HTTP/2
    that is GOAWAY, and the requests on their way are served. *)
val share :
  sw:Eio.Switch.t ->
  limits:Limits.t ->
  leaving:unit Eio.Promise.t ->
  clock:_ Eio.Time.clock ->
  mono_clock:_ Eio.Time.Mono.t ->
  (peer:Eio.Net.Sockaddr.stream -> (Application.t -> unit) -> unit) ->
  shared

(** What a client speaks. With TLS the two sides have agreed on it before the first byte.
    Without, nobody knows: a client that begins with HTTP/2 has to be sure that this side
    can do it (RFC 9113 §3.3). *)
type protocol =
  | Http1
  | Http2
  | By_first_bytes  (** Either. *)

(** [serve shared ~peer ~protocol ~reset flow] serves the client at the other end of
    [flow] until one side ends the connection. The caller closes [flow]
    afterwards. [reset] is called when that would make a cut response look
    complete, and has to prevent it. It must not wait. *)
val serve :
  shared ->
  peer:Eio.Net.Sockaddr.stream ->
  protocol:protocol ->
  reset:(unit -> unit) ->
  _ Eio.Flow.two_way ->
  unit

(** [finish shared] is for a server that stops. A connection between two
    requests ends at once, and one that is working on requests after their
    responses. A new connection still has {!Limits.t.close} seconds to begin its
    first request, or with HTTP/2 its first requests. *)
val finish : shared -> unit
