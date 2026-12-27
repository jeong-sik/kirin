(** Tests of applications: a network in memory, whose servers are handlers.

    {[
      module Client = Kirin_client
      module T = Kirin_testing

      let a_login () =
        T.run @@ fun t ->
        T.serve t "https://accounts.example" fake_accounts;
        T.serve t "http://localhost" (My_app.routes ~client:(T.client t));
        let ann = T.visitor t in
        let fields = Client.form [ "name", "ann" ] in
        let page = T.ok (Client.post ann "http://localhost/login" ~body:fields ~redirects:1) in
        assert (page.body = "Hello, ann");
        T.sleep t (31. *. 86_400.);
        let page = T.ok (Client.get ann "http://localhost/") in
        assert (page.status = `See_other)
    ]}

    Between the test and a handler is what a program has in production:
    {!Kirin.Server.serve} and {!Kirin_client}. Only the network and the clock are made for
    the test. So it sees what a user gets, with limits, compression, cookies, HEAD, 304 and
    streams.

    {b What a handler returns} is easier to see without a network:
    [Kirin.Server.answer handler (Kirin.Request.make `GET "/users/1")] is its response. It
    needs an event loop only when the handler waits for something, and [run (fun _ -> ...)]
    is one. The network is for tests with several requests, with time, streams, WebSockets
    or other servers, and for what happens on a connection.

    It works with every test framework: what goes wrong is an exception.

    @since 3.0.0 *)

(** {1 A test} *)

(** A network with its servers, and a clock. *)
type t

(** [run fn] is [fn t], in an event loop of its own.

    {b Time} begins at [now] (default: 2000-01-01 00:00 UTC), and goes on when everybody
    waits. So a test of a limit takes no time, however long the limit is.
    {!Kirin.Time_compat} has this time as well while [fn] runs, and then again the one that
    it had before. It is one for the whole program, so two [run] at the same time, in two
    domains, would disturb each other.

    {b The end.} When [fn] returns, what still runs is cancelled: the servers, and all that
    was started in {!switch}. When [fn] raises, [run] raises the same. When something in
    {!switch} fails, or a server does, the test ends with that exception. An exception of a
    handler is none of these: it is a 500 for the client and an error in the log, as in
    production.

    {b A test that would never end fails.} When somebody waits for something that does not
    come, the clock goes on. When it has gone on for a week, and the test itself was not in
    {!sleep}, [run] raises [Failure]. It does so as well when the test is over and something
    waits for ever that cannot be cancelled.

    {b Nothing comes from outside.} Eio has no files, sockets, processes and threads here.
    There are none in {!env}, and [Eio_unix.sleep] and [Eio_unix.run_in_systhread] raise
    [Effect.Unhandled], which is a 500 when a handler does it. The calls of the standard
    library work, and so do the parts of Kirin that read files. For everything else there is
    {!create}. *)
val run : ?now:float -> (t -> 'a) -> 'a

(** [create ~sw ~env ()] is the same network in an event loop that is there already, for a
    test with a database, files or processes:

    {[
      let a_new_user () =
        Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        let db = Result.get_ok (Kirin_db.connect ~sw ~env "sqlite3::memory:") in
        My_app.create_tables db;
        let t = T.create ~sw ~env () in
        T.serve t "http://localhost" (My_app.routes db);
        let fields = Client.form [ "name", "ann" ] in
        let answer = T.ok (Client.post (T.client t) "http://localhost/users" ~body:fields) in
        assert (answer.status = `Created)
    ]}

    The time is the one of [env], so a limit of a minute takes a minute, and nobody ends a
    test that waits for ever. Everything ends with [sw]. *)
val create :
  sw:Eio.Switch.t ->
  env:< clock : _ Eio.Time.clock ; mono_clock : _ Eio.Time.Mono.t ; .. > ->
  unit ->
  t

(** {1 Time} *)

(** [now t] is the time in seconds since 1970. *)
val now : t -> float

(** [sleep t seconds] waits. In {!run}, everything that was due until then has happened
    when it returns, on both clocks of {!env}: [sleep t 0.] is enough to see what a server
    does after its response. With {!create} it does nothing but wait. *)
val sleep : t -> float -> unit

(** [wait_until t condition] returns when [condition ()] is [true], such as when a job of the
    application is done. It works with {!create} too.

    Take it instead of a loop. A loop with {!sleep} never ends when nothing comes, because a
    test may sleep as long as it wants to. In one with [Eio.Fiber.yield] the clock of {!run}
    stands still.

    It looks at once, then when everything is done that needs no time, and then again after
    every ten-thousandth of [within], but not more often than every thousandth of a second.
    So the clock can have gone on for as much longer than it had to.

    @param within how many seconds this may take (default: 60).
    @raise Failure if [condition ()] is still [false] then. *)
val wait_until : ?within:float -> t -> (unit -> bool) -> unit

(** {1 Servers} *)

(** [serve t origin handler] serves [handler] at [origin], which is the beginning of a URL
    such as ["http://localhost"], ["http://localhost:8000"] or ["https://accounts.example"].
    Any host can be named, and nobody else exists: a request for another one is the error
    [Unknown_host], and nothing gets out of the program.

    With [https] the server does TLS, with a certificate that the clients of [t] trust.

    @param config as for {!Kirin.Server.serve} (default: {!Kirin.Server.default_config}
    without the line in the log about each request). [origin] decides about its [host], its
    [port] and its [tls]. There is no operating system here for [backlog], [reuse_port] and
    [cleanup], and one domain runs everything, whatever [domains] says.
    @param address of the host, for a test of what a client is allowed to reach. The
    default is 127.0.0.1 for [localhost], and something public for the others. A host has one
    address: when it had another one before, it has moved.
    @raise Invalid_argument if [origin] is none, if somebody is there already, or for a
    [config] with which {!Kirin.run} would not start. *)
val serve :
  ?config:Kirin.Server.config ->
  ?address:string ->
  t ->
  string ->
  (Kirin.Request.t -> Kirin.Response.t) ->
  unit

(** [serve_by_hand t origin play] is a server that the test plays itself, without HTTP:
    [play flow] writes what it likes on each connection, which is closed when it returns. So
    a test sees what an application makes of an answer that is cut, is no HTTP, or never
    comes:

    {[
      T.serve_by_hand t "https://accounts.example" (fun flow ->
        Eio.Flow.copy_string "HTTP/1.1 200 OK\r\nContent-Length: 3\r\n\r\nan" flow)
    ]}

    What the client sends can be read from [flow]. With [https] the network does TLS, and
    [flow] is what is said inside of it. [Eio.Flow.shutdown flow `Send] says goodbye there;
    without that the client can tell that the connection was cut.

    A client may leave at any time. What [play] gets then, [End_of_file] or [Eio.Io], ends
    only this connection. Any other exception of [play] ends the test.

    @param address as for {!serve}.
    @raise Invalid_argument as {!serve} does. *)
val serve_by_hand :
  ?address:string -> t -> string -> (Eio.Flow.two_way_ty Eio.Resource.t -> unit) -> unit

(** [stop t origin] stops the server there as a signal does it. For the [notice] of its
    config it serves as before, while {!Kirin.Health} says that it is not ready. Then it takes
    no new client, event streams and WebSockets end, the requests that are running have the
    [grace] of the config, and what is left after that is cancelled. With {!serve_by_hand}
    that is everything, at once. When [stop] returns nothing of it runs any more, so a test
    can look at what it did last. After that [origin] can be served again, as when a program
    is started anew.
    @raise Invalid_argument if nobody is there, or if it was told to stop already. *)
val stop : t -> string -> unit

(** {1 Clients} *)

(** [client t] is a new client on this network. *)
val client : t -> Kirin_client.t

(** [visitor t] is a new client that keeps cookies, as a browser does. *)
val visitor : t -> Kirin_client.t

(** [from address t] is [t] for clients at another address than 127.0.0.1:
    [visitor (from "203.0.113.7" t)]. It is what {!Kirin.Request.client} says, and with
    a proxy there, what {!Kirin.Proxies.trust} has to know.
    @raise Invalid_argument if [address] is not an IP address. *)
val from : string -> t -> t

(** [in_pieces n t] is [t] for clients whose connections cut what is written, and join it:
    [client (in_pieces 1 t)]. A real network does so where it likes. In [t] itself a read
    gets what one write has left there, so a program looks right that takes this for a rule.
    Here a read gets [n] bytes, or all that have arrived when these are fewer, on both sides:
    with [1] each byte comes alone, and with [max_int] everything comes at once. With [https]
    who reads still gets whole records of TLS.
    @raise Invalid_argument if [n] is less than 1. *)
val in_pieces : int -> t -> t

(** [ok result] is what is in the [Ok].
    @raise Failure for an [Error], with its text. *)
val ok : ('a, Kirin_client.Error.t) result -> 'a

(** What a browser adds to a form that a page of another site has sent, to see whether an
    application protects itself, for example with {!Kirin.Cross_origin}:

    {[
      let forged = Client.post ann url ~body ~headers:T.from_another_site in
      assert ((T.ok forged).status = `Forbidden)
    ]}

    The cookies of [ann] go with it. A browser would leave out those that are [SameSite],
    so this shows what protects apart from them. *)
val from_another_site : (string * string) list

(** {1 For the application} *)

(** Lives as long as the test, for what an application starts next to its server. *)
val switch : t -> Eio.Switch.t

(** The clocks of the test, for [Kirin.Cache.create ~clock:(env t)#mono_clock ()] and
    [Kirin.Schedule.run ~stop ~env:(env t)]. No signal comes in {!run}, so a schedule needs
    its [stop] there.

    [net] is not the network of [t], and fails when it is used: it is here because
    {!Kirin_client.create} asks for one. What is run in another domain runs in this one. *)
val env :
  t ->
  < clock : float Eio.Time.clock_ty Eio.Resource.t
  ; mono_clock : Eio.Time.Mono.ty Eio.Resource.t
  ; net : Eio_mock.Net.t
  ; domain_mgr : Eio.Domain_manager.ty Eio.Resource.t >

(** With these three an application makes its own client:
    [Kirin_client.create ~sw ~env ~network:(network t) ~trust:(trust t) ~random:(random t) ()]. *)
val network : t -> Kirin_client.Network.t

val trust : t -> Kirin_client.Trust.t

(** [random t limit] is a number between 0 and [limit]. The first call gets the same one in
    every run of the program, and so does the second. So a test that waits by chance, as a
    client does before another try, takes the same time in every run. *)
val random : t -> float -> float

(** {1 WebSockets} *)

(** A page that has opened a WebSocket. *)
module Websocket : sig
  type network := t
  type t

  type message = Kirin.Websocket.message =
    | Text of string
    | Binary of string

  (** The server has answered something else, such as a 403. *)
  exception Refused of string Kirin_client.response

  (** [connect t url] opens a WebSocket at [url], such as ["ws://localhost/chat"].

      @param visitor whose cookies go with the request.
      @param headers are sent too. A browser always sends the [Origin] of the page: it is
      the one of [url], unless there is another one here.
      @param protocols the subprotocols that the client speaks.
      @raise Refused if the server does not agree.
      @raise Failure if there is no server. *)
  val connect :
    ?visitor:Kirin_client.t ->
    ?headers:(string * string) list ->
    ?protocols:string list ->
    network ->
    string ->
    t

  (** The subprotocol that the server has chosen. *)
  val protocol : t -> string option

  (** @raise Failure if the connection has ended. *)
  val send : t -> message -> unit

  (** [receive ws] waits for the next message. [None] is the end of the connection. *)
  val receive : t -> message option

  (** [close ws] says goodbye, and waits until the server has done so too. *)
  val close : ?code:int -> ?reason:string -> t -> unit

  (** [closed ws] waits for the end of the connection. It is the code and the reason that a
      browser tells its page: those that the server has sent, 1005 when it gave no code,
      and 1006 when the connection ended without a goodbye. *)
  val closed : t -> int * string

  (** [vanish ws]: from now on the client takes nothing and answers nothing, not even a
      ping, like a laptop that somebody has closed. The connection is still open. *)
  val vanish : t -> unit
end

(** {1 Byte by byte} *)

(** A connection on which the test itself writes, for clients that are slow, leave in the
    middle, or do not speak HTTP. *)
module Connection : sig
  type network := t
  type t

  (** [connect t origin] is a connection to the server at [origin]. With [https] it is the
      one below TLS.
      @raise Failure if there is no server. *)
  val connect : network -> string -> t

  (** [pair t] is a connection to nobody: the end of the client, and the one for the code
      that plays the server. That code can be a client as well, when the test plays the
      server.

      The end for the code is no kinder than a socket is with Eio. A read or a write waits
      for its turn before it does anything. One that still runs when this end is closed
      goes on, and only then is the connection closed. *)
  val pair : network -> t * [ `Generic ] Eio.Net.stream_socket_ty Eio.Resource.t

  (** [flow c] is the end of the client for a library that reads and writes by itself, to
      speak another protocol with the server for example. The functions below go on
      telling what has happened. *)
  val flow : t -> [ `Generic ] Eio.Net.stream_socket_ty Eio.Resource.t

  (** {2 What the client does} *)

  (** [send c bytes]: the server reads [bytes] at once, and not together with those of
      another [send], unless {!in_pieces} says otherwise. When it has closed the connection
      they are lost.
      @raise Failure after {!leave}. *)
  val send : t -> string -> unit

  (** The client sends nothing more, and the server finds the end. What the server still
      writes arrives. *)
  val leave : t -> unit

  (** The connection breaks: for the server, reading and writing fail from now on. *)
  val reset : t -> unit

  (** [take_only c n]: the client takes [n] more bytes, and then no more, until the next
      [take_only]. At first it takes everything. What is read from {!flow} makes room for
      as much again. *)
  val take_only : t -> int -> unit

  (** {2 What the server has done} *)

  (** All bytes that have come so far. *)
  val received : t -> string

  (** The same, as it came: each write of the server with its time. *)
  val writes : t -> (float * string) list

  (** How many of the bytes that were sent the server has read. *)
  val bytes_read : t -> int

  (** When the server has said that nothing more will come, to go on reading. It is [None]
      also when it has closed the connection at once. *)
  val ended_at : t -> float option

  (** [await_closed c] waits until the server has closed the connection. It is the time of
      that. *)
  val await_closed : t -> float

  val is_closed : t -> bool
end
