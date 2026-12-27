(** Starting and stopping an HTTP server.

    {!start} is for a program that is nothing but a server. {!run} does the same
    inside a program that has more to do, such as opening a database:
    {[
      let () =
        Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        match Kirin_db.connect ~sw ~env "sqlite3:app.db" with
        | Ok db -> Kirin.run ~sw ~env ~port:8000 (routes db)
        | Error e -> failwith (Kirin_db.error_to_string e)
    ]}

    {1:stopping Stopping}

    SIGTERM and SIGINT (Ctrl-C) stop a server in steps:
    + For [notice] seconds everything goes on, but {!Health} already says that
      the server is not ready, and each connection ends with its next response. A
      load balancer has the time to look for another server.
    + The server takes no new clients. WebSockets and the streams of {!Sse.follow}
      end, so that their clients connect again, elsewhere. The requests that are
      running, and {!Request.background}, have [grace] seconds. What is left then is
      cancelled.
    + {!run} returns, and the program does what comes after it. What belongs to
      its switch, such as a database, is closed when that ends. If the program is
      still there after [cleanup] seconds, the operating system ends it (SIGALRM).

    Some things cannot be cancelled, such as a statement that a database has not
    answered yet. {!run} waits one second for them, and then returns without them.
    The switch still waits for their end. The last spans of a [tracer] have two seconds
    more, and the last lines of the log have one when nobody reads it.

    A signal is for the whole program. It stops all servers that {!run} has
    started, and none is started after it. A second Ctrl-C ends the program at
    once.

    @since 1.0.0
    @status stable *)

(** {1 Configuration} *)

(** Who may speak HTTP/2. Over one connection a browser asks for a hundred things at the
    same time then, and with HTTP/1.1 for six over as many connections.

    Browsers do it with TLS only. [`Always] is for a proxy that was told to do it without
    TLS: it begins with HTTP/2 at once, and does not ask first. Everybody can still use
    HTTP/1.1. *)
type http2 = [ `Never | `With_tls | `Always ]

type config = {
  host : string;
      (** The address to listen on, or a name for it. ["127.0.0.1"] is reached from
          this machine only; ["0.0.0.0"] is every IPv4 address of it, and ["::"]
          every address. *)
  port : int;  (** 0 takes a free one, see [on_ready]. *)
  tls : Kirin_http.Secure.t option;
      (** HTTPS, with a certificate: [Kirin_tls.server] in the library [kirin-tls] makes
          it. A server has one port, so HTTP and HTTPS are two servers, see {!run}. *)
  http2 : http2;
  backlog : int;  (** Clients that wait to be accepted. *)
  reuse_port : bool;
      (** Several processes may listen on the port at the same time, see
          {!Cluster}. Without it a second server on the port is an error. macOS
          takes one for ["127.0.0.1"] and one for ["0.0.0.0"] for two different
          things, and lets both have the same port. *)
  domains : int;
      (** How many domains, that is cores, run handlers. With more than one, two
          handlers can run at the very same time, and what they share needs a
          lock. That includes every [ref] and [Hashtbl]. For state that belongs to
          one domain there is {!Owner}. OCaml allows 128 in a program. *)
  max_connections : int;
      (** Open connections. At the limit new clients wait. Each WebSocket is a request too,
          and so is each event stream: for more of them than [max_requests], that one has to
          go up as well. *)
  max_requests : int;
      (** Requests that are not over, for all [domains] together. Above that they get a 503
          before their handler runs. With HTTP/1.1 there are never more of them than
          connections, but with HTTP/2 a client can have a hundred on each.

          WebSockets and event streams count too. A server with many of them needs more, here
          and in [max_connections]. *)
  max_unsent : int;
      (** Bytes of responses that wait for their clients, for all [domains] together. Each
          text counts once, also when it is on its way to a thousand clients, and those
          under 4 KiB do not count.

          Clients that ask for much and read nothing would fill the memory. So from a quarter
          of [max_unsent] on they have less time to take the next 64 KiB: it goes down
          from [limits.write] to [limits.close], which it reaches at a half. The same happens
          when so many responses wait that they are a quarter of [max_requests]. A request
          gets a 503 before its handler runs when all of [max_unsent] is used.

          A program with less than a gigabyte of memory needs a lower number, and one that
          returns larger responses as a whole text needs a higher one. It is better to
          {!Response.stream} those. *)
  limits : Kirin_http.Limits.t;  (** Times and sizes for each connection. *)
  notice : float;  (** Seconds, see {{!stopping}above}. *)
  grace : float;  (** Seconds, or [infinity]. *)
  cleanup : float;  (** Seconds, or [infinity]. *)
  on_finished : Finished.t -> unit;
      (** Is told about each request when it is over, also about one that no handler has
          seen. With HTTP/1.1 the next request of the same connection waits for it, and
          nobody cancels it. What it raises goes to the log. With several [domains] it is
          called in all of them, also at the same time. *)
  metrics : Metrics.t option;
      (** Where the server counts its requests and connections, see {!Metrics.server}. *)
  tracer : Trace.t option;  (** Gets a span for each request, see {!Trace.request}. *)
}

(** 127.0.0.1, port 8000, without TLS, HTTP/2 [`With_tls], one domain, 1,000 connections,
    10,000 requests, 256 MiB that wait for clients, and {!Kirin_http.Limits.default}. No
    [notice], 8 seconds of [grace] and 5 for [cleanup]: Docker and Cloud Run kill a program
    10 seconds after they told it to stop. With a [tracer], whose last spans can take 2
    seconds, 6 seconds of [grace] fit.
    [on_finished] is {!Logger.finished}, which writes one line for each request; [ignore]
    writes none. No [metrics] and no [tracer]. *)
val default_config : config

(** {1 Serving} *)

type listen_error =
  | Unknown_host  (** There is no address for this name. *)
  | System of Unix.error
      (** [EADDRINUSE] when another server has the port, [EACCES] when this user may
          not have it, [EADDRNOTAVAIL] when the address is not one of this
          machine. *)

exception Cannot_listen of { host : string; port : int; error : listen_error }

(** [start handler] serves [handler] until a signal {{!stopping}stops} it. It
    starts Eio itself, so it cannot be called inside [Eio_main.run]. The arguments
    are those of {!run}. *)
val start :
  ?config:config ->
  ?host:string ->
  ?port:int ->
  ?tls:Kirin_http.Secure.t ->
  ?on_ready:(Eio.Net.Sockaddr.stream -> unit) ->
  (Request.t -> Response.t) ->
  unit

(** [run ~sw ~env handler] serves [handler] and returns when the server has
    {{!stopping}stopped}. [sw] is the switch of the program: it waits for what could not
    be cancelled.

    Until [run] returns, threads write the {!Logger}'s lines. A domain does not end before
    its threads, so when [run] is called in another one than the first, and nobody reads the
    log, that domain has to wait for somebody who does. So has the domain that waits for its
    end, with all of its fibers.

    A program that opens the port again and again, until nobody else has it, can
    call [run] in a loop: between two calls the signals do what they did before.

    Several servers can run at the same time, each with a handler and a [config] of its
    own. This one sends who comes without HTTPS to the port that has it:
    {[
      let host = "0.0.0.0" and tls = Kirin_tls.server certificate in
      Eio.Fiber.both
        (fun () -> Kirin.run ~sw ~env ~host ~port:443 ~tls routes)
        (fun () -> Kirin.run ~sw ~env ~host ~port:80 (Kirin.moved_to "https://example.com"))
    ]}

    @param host replaces the one of [config].
    @param port replaces the one of [config].
    @param tls replaces the one of [config].
    @param stop stops the server when it is resolved. [run] leaves the signals
      alone then, and never ends the program.
    @param on_ready is called with the address when clients can connect. By default
      a line in the log has the URL. Kirin writes nothing to standard output, which
      belongs to the program.
    @raise Cannot_listen before anything is served.
    @raise Invalid_argument for a [config] that makes no sense, such as no
      domain. *)
val run :
  ?config:config ->
  ?host:string ->
  ?port:int ->
  ?tls:Kirin_http.Secure.t ->
  ?stop:unit Eio.Promise.t ->
  ?on_ready:(Eio.Net.Sockaddr.stream -> unit) ->
  sw:Eio.Switch.t ->
  env:
    < net : _ Eio.Net.t ;
      clock : _ Eio.Time.clock ;
      mono_clock : _ Eio.Time.Mono.t ;
      domain_mgr : _ Eio.Domain_manager.t ;
      fs : Eio.Fs.dir_ty Eio.Path.t ;
      .. > ->
  (Request.t -> Response.t) ->
  unit

(** [stop_on_signal ~sw ~within] is resolved when SIGTERM or SIGINT comes, for a
    program with more to stop than its servers:
    {[
      let stop = Kirin.Server.stop_on_signal ~sw ~within:30. in
      Eio.Fiber.both
        (fun () -> Kirin.run ~sw ~env routes)
        (fun () -> take_jobs_until stop)
    ]}
    The operating system ends the program if it is still there [within] seconds
    after the signal. *)
val stop_on_signal : sw:Eio.Switch.t -> within:float -> unit Eio.Promise.t

(** [go_on ()] is for a program that does not end after a signal has stopped its
    servers, such as a test. Nothing ends it any more, the signals do what they did
    before, and servers can run again. {!start} does this when it returns. *)
val go_on : unit -> unit

(** [answer handler req] is what the client gets when [handler] serves [req]: when it
    raises, the response to the exception. This is for the tests of what fails,
    because a router lets an exception through as any other function does:
    {[
      let response = Kirin.Server.answer app (Kirin.Request.make `GET "/broken") in
      assert (Kirin.Response.status_code response = 500)
    ]} *)
val answer : (Request.t -> Response.t) -> Request.t -> Response.t

(** [check config] is what {!run} begins with, for a program that calls {!serve}.
    @raise Invalid_argument for a [config] that makes no sense, such as no domain. *)
val check : config -> unit

(** [serve ~env ~socket handler] is the part of {!run} that serves: in this domain,
    on [socket], which the caller is already listening on. It sets up neither the
    log nor signals. Of [config] it uses [tls], [http2], [max_connections], [max_requests],
    [max_unsent], [limits], [on_finished], [metrics] and [tracer].

    When [stop] is resolved, no new connection is accepted, running requests get
    their responses, and [serve] returns. To give them only so much time, cancel
    [serve].

    @param leaving says that [stop] will be resolved soon. It begins the time that
    [notice] is for {!run}, and is [stop] itself unless it is given. *)
val serve :
  ?config:config ->
  ?stop:unit Eio.Promise.t ->
  ?leaving:unit Eio.Promise.t ->
  env:< clock : _ Eio.Time.clock ; mono_clock : _ Eio.Time.Mono.t ; .. > ->
  socket:_ Eio.Net.listening_socket ->
  (Request.t -> Response.t) ->
  unit
