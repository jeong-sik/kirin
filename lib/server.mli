(** Server module - Eio-based HTTP server with multicore support.

    @since 1.0.0
    @status stable *)

(** Server configuration. *)
type config = {
  port : int;
  host : string;
  backlog : int;
  request_timeout : float;
  stream_read_timeout : float;
  max_body_size : int;
}

(** Default server configuration (port 8000, 30s request timeout). *)
val default_config : config

(** [serve ?config ~sw ~env ~socket handler] serves [handler] on [socket],
    a socket the caller is already listening on. [config.port] and
    [config.backlog] are not used. A client may connect as soon as the
    caller's [Eio.Net.listen] has returned; with [run], which listens itself,
    the caller cannot tell when that has happened (on eio_linux, listening
    suspends the fiber). *)
val serve :
  ?config:config ->
  sw:Eio.Switch.t ->
  env:< clock : _ Eio.Time.clock ; .. > ->
  socket:_ Eio.Net.listening_socket ->
  Router.handler ->
  unit

(** [run ?config ~sw ~env handler] runs the server within an existing Eio switch.
    Use this when you need control over the Eio environment. *)
val run :
  ?config:config ->
  sw:Eio.Switch.t ->
  env:< net : _ Eio.Net.t ; clock : _ Eio.Time.clock ; .. > ->
  Router.handler ->
  unit

(** [start ?port ?request_timeout ?stream_read_timeout ?max_body_size ?domains handler]
    is the main entry point. Sets up Eio, multicore domains, and starts serving.
    Blocks until the server shuts down.
    @param max_body_size Maximum request body size in bytes (default: 10 MB). *)
val start :
  ?port:int ->
  ?request_timeout:float ->
  ?stream_read_timeout:float ->
  ?max_body_size:int ->
  ?domains:int ->
  Router.handler ->
  unit
