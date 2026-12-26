(** The domain that some state belongs to.

    A [Hashtbl] or a [ref] breaks when two domains use it at the same time. With one domain
    for everything that cannot happen, but then whatever keeps this domain busy keeps all
    clients waiting, the health check too. So let the server run in a domain of its own,
    leave the state where it is, and send there what needs it:
    {[
      let () =
        Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        let owner = Kirin.Owner.here ~sw in
        let rooms = Hashtbl.create 16 in
        let room req =
          let name = Kirin.param "name" req in
          match Kirin.Owner.run owner (fun () -> Hashtbl.find_opt rooms name) with
          | Some people -> Kirin.json (`Int people)
          | None -> Kirin.not_found ()
        in
        Eio.Fiber.fork_daemon ~sw (fun () -> count_people rooms);
        Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) (fun () ->
          Eio.Switch.run (fun sw ->
            Kirin.run ~sw ~env (Kirin.router [ Kirin.get "/rooms/:name" room ])))
    ]}
    What comes back from the owner is used in two domains. So it has to be a value that
    nobody changes any more, and not the table itself.

    @since 3.0.0
    @status stable *)

type t

(** [here ~sw] is the domain that calls it, until [sw] ends. It does not keep [sw] open.
    @raise Invalid_argument if [sw] belongs to another domain. *)
val here : sw:Eio.Switch.t -> t

(** [run t fn] is [fn ()], but in the domain of [t]. A caller that is in this domain
    already just calls [fn]. For all others:

    - What [fn] returns is the result, and what it raises is raised here.
    - [fn] has a fiber of its own, so it may wait. Others of these functions, and the other
      fibers of the domain, go on meanwhile. As long as none of them waits, none can
      come in between, so a few lines without Eio need no lock.
    - When the caller is cancelled, because its client has left or its time is over, then so
      is [fn], and [run] returns when it has ended. When it has not begun yet, it never
      does, and [run] returns at once.
    - The log knows for which request [fn] runs, a {!Trace.span} in it is a part of the one
      of the caller, and what {!Middleware.provide} has provided is there.

    @raise Gone when the switch of [t] has ended, or ends before [fn].
    @raise Effect.Unhandled in a thread without an event loop, such as those of
    [Eio_unix.run_in_systhread], also in the domain of [t]. [fn] does not run then. *)
val run : t -> (unit -> 'a) -> 'a

exception Gone

(** [handler t handle] is a handler that runs [handle] in the domain of [t], for code that uses
    the state everywhere. As a middleware it is for a group of routes:
    {[
      Kirin.router
        (Kirin.get "/assets/*" assets
         :: Kirin.through [ Kirin.Owner.handler owner ] routes_with_state)
    ]}
    - The body is read before, because only the domain of the connection can do that. So a
      body that is too long is a 413 before [handle] is called, and
      {!Request.set_body_limit} has to be outside.
    - The function of a streamed response runs in the domain of [t] too. Each piece goes
      to the domain of the connection, and [send] returns when the client's connection has
      taken it.
    - {!Request.background} and {!Request.fork} run their function there as well.
    - A response that takes over the connection, such as a {!Websocket}, raises
      [Invalid_argument]: its messages are read and written in the domain of the connection.
      Keep its route out of here, and call {!run} for what it needs. *)
val handler : t -> Middleware.t
