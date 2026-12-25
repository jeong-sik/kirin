(** Server module - Eio-based HTTP server with multicore support.

    @since 1.0.0
    @status stable *)

(** Server configuration. *)
type config = {
  port : int;
  host : string;
  backlog : int;
  max_connections : int;  (** Open connections. At the limit new clients wait. *)
  limits : Kirin_http.Limits.t;  (** Times and sizes for each connection. *)
}

(** Port 8000, 1,000 connections, {!Kirin_http.Limits.default}. *)
val default_config : config

(** [serve ~env ~socket handler] serves [handler] on [socket], a socket the
    caller is already listening on. [config.port] and [config.backlog] are not
    used. A client may connect as soon as the caller's [Eio.Net.listen] has
    returned; with [run], which listens itself, the caller cannot tell when that
    has happened (on eio_linux, listening suspends the fiber).

    When [stop] is resolved, no new connection is accepted, running requests get
    their responses, and [serve] returns. To give them only so much time, cancel
    [serve]. *)
val serve :
  ?config:config ->
  ?stop:unit Eio.Promise.t ->
  env:< clock : _ Eio.Time.clock ; mono_clock : _ Eio.Time.Mono.t ; .. > ->
  socket:_ Eio.Net.listening_socket ->
  Router.handler ->
  unit

(** [run ~sw ~env handler] listens on [config.port] and serves [handler] within
    an existing Eio switch. Use this when you need control over the Eio
    environment. *)
val run :
  ?config:config ->
  ?stop:unit Eio.Promise.t ->
  sw:Eio.Switch.t ->
  env:
    < net : _ Eio.Net.t ; clock : _ Eio.Time.clock ; mono_clock : _ Eio.Time.Mono.t ; .. > ->
  Router.handler ->
  unit

(** [start handler] is the main entry point. It sets up Eio and one server for
    each of [domains], and blocks until the process ends. *)
val start :
  ?port:int -> ?limits:Kirin_http.Limits.t -> ?domains:int -> Router.handler -> unit
