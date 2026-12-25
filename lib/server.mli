(** Server module - Eio-based HTTP server with multicore support.

    @since 1.0.0
    @status stable *)

(** Server configuration. *)
type config = {
  port : int;
  host : string;
  backlog : int;
  request_timeout : float;
  write_timeout : float;
      (** Seconds a connection may go without taking any more of the response
          before it is closed. A streamed body whose next chunk is not ready
          yet does not count: only waiting for the client does. The operating
          system buffers a part of the response and takes more only after the
          client has read a good part of that, up to some megabytes. So a
          client that reads, but less than that within this time, is dropped
          like one that reads nothing. *)
  max_body_size : int;
}

(** Default server configuration (port 8000, 30s request timeout, 60s write
    timeout, 10 MB request bodies). *)
val default_config : config

(** [serve ?config ~env ~socket handler] serves [handler] on [socket],
    a socket the caller is already listening on. [config.port] and
    [config.backlog] are not used. A client may connect as soon as the
    caller's [Eio.Net.listen] has returned; with [run], which listens itself,
    the caller cannot tell when that has happened (on eio_linux, listening
    suspends the fiber). *)
val serve :
  ?config:config ->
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

(** [start ?port ?request_timeout ?write_timeout ?max_body_size ?domains handler]
    is the main entry point. Sets up Eio, multicore domains, and starts serving.
    Blocks until the server shuts down.
    @param write_timeout See {!type-config} (default: 60 s).
    @param max_body_size Maximum request body size in bytes (default: 10 MB). *)
val start :
  ?port:int ->
  ?request_timeout:float ->
  ?write_timeout:float ->
  ?max_body_size:int ->
  ?domains:int ->
  Router.handler ->
  unit
