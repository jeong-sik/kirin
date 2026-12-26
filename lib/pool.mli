(** A pool of connections that several fibers and domains share.

    A pool opens connections when they are needed, up to a limit, lends each
    one to one caller at a time and keeps it open for the next caller.

    {[
      let connect_to net address ~sw =
        match Eio.Net.connect ~sw net address with
        | socket -> Ok socket
        | exception (Eio.Io _ as error) -> Error error

      let ask_upstream sockets question =
        Kirin.Pool.use sockets (fun socket ->
          Eio.Flow.copy_string (question ^ "\n") socket;
          Eio.Buf_read.(line (of_flow socket ~max_size:4096)))

      (* In the main function of the server: *)
      let sockets =
        Kirin.Pool.create ~sw ~clock:(Eio.Stdenv.mono_clock env) ~max_size:20
          (connect_to (Eio.Stdenv.net env) (`Tcp (Eio.Net.Ipaddr.V4.loopback, 9000)))
    ]}

    {b Who opens and closes.} Each connection has a fiber and a switch of its
    own. [connect] runs there, and the connection is closed by ending that
    switch. A caller only borrows.

    {b Domains.} These fibers run in the domain that called {!create}, or with
    [domain_mgr] in one that the pool starts for them. {!use} and {!stats} may
    be called from every domain. A connection is used by one domain at a time,
    but not always by the one that opened it. *)

type ('conn, 'err) t
(** A pool of ['conn]. ['err] is what [connect] returns when it fails. *)

type 'err error =
  | Timeout  (** No connection came free within [acquire_timeout] seconds. *)
  | Closed  (** The switch of the pool has ended. *)
  | Connect of 'err
      (** [connect] returned this error while the caller waited. When a
          connection cannot be opened, everybody who waits at that moment gets
          the error. *)

val create :
  sw:Eio.Switch.t ->
  clock:_ Eio.Time.Mono.t ->
  ?domain_mgr:_ Eio.Domain_manager.t ->
  ?min_size:int ->
  ?max_size:int ->
  ?idle_timeout:float ->
  ?max_age:float ->
  ?acquire_timeout:float ->
  ?check:('conn -> bool) ->
  ?pp_connect_error:(Format.formatter -> 'err -> unit) ->
  (sw:Eio.Switch.t -> ('conn, 'err) result) ->
  ('conn, 'err) t
(** [create ~sw ~clock connect] is a pool that lives as long as [sw].

    [connect ~sw:connection_sw] opens a connection and ties it to
    [connection_sw], which is not [sw]: the pool ends it to close the
    connection. A resource that takes no switch is tied with
    [Eio.Switch.on_release]. If [connect] raises, the callers that wait get the
    exception. If a fiber that [connect] started on [connection_sw] fails later,
    the connection is not lent again.

    When [sw] ends, idle connections are closed, and callers that wait or come
    later get [Closed]. [sw] waits for the connections that are lent and closes
    each one when it comes back. The fibers of the pool are daemons: a pool does
    not keep [sw] from ending.

    All times are seconds on [clock], and [infinity] means never.

    @param domain_mgr For a [connect] that blocks its domain, as some C
      libraries do. The pool starts a domain, which ends with the pool.
      [connect] runs there, and so does what it ties to its switch; both must
      not touch what belongs to another domain, [sw] for example. Connections
      are opened one after another, and [sw] waits for a [connect] that is
      running. Without [domain_mgr], [connect] runs in this domain, several
      times at once when several callers wait.
    @param min_size Connections that stay open without a caller. They are
      opened at once, and one that is closed is replaced. If that fails the
      pool tries again every second. Default 0.
    @param max_size The most connections that exist at one time, those that are
      being opened or closed included. Default 10.
    @param idle_timeout A connection that nobody borrowed for this long is
      closed, unless it is one of the last [min_size]. Default 300.
    @param max_age A connection that was opened this long ago is closed as soon
      as it is idle. Default [infinity].
    @param acquire_timeout How long {!use} waits for a connection, unless
      [check] takes longer. Default 30.
    @param check Called in the fiber of the borrower before an idle connection
      is lent, to find out whether it still works. If it returns [false] or
      raises, the connection is closed. After [false] the borrower waits for a
      new connection, or for one that comes back; it does not check a second
      one. Default: always [true].
    @param pp_connect_error Prints an error of [connect] that no caller was
      there to get, for the log. Without it, the log only says that there was
      one.
    @raise Invalid_argument if [max_size < 1], if [min_size] is not between 0
      and [max_size], or if one of the times is not positive. *)

val use :
  ?acquire_timeout:float -> ('conn, 'err) t -> ('conn -> 'a) -> ('a, 'err error) result
(** [use pool f] borrows a connection, calls [f] with it and returns [Ok] with
    the result of [f]. Callers that have to wait are served in the order in
    which they came. On [Error], [f] was not called.

    When [f] returns, the connection goes back to the pool. When [f] raises or
    its fiber is cancelled, the connection is closed, because it may have
    stopped in the middle of an exchange, and the exception is raised again.
    That is also the way to get rid of a connection that turned out to be
    broken. A caller that is cancelled before [f] starts leaves the connection
    to the next one.

    [f] must not keep the connection, nor call [use] on the same pool: with
    every connection lent to callers that wait for a second one, all of them
    wait until [acquire_timeout].

    @param acquire_timeout For this call, in place of the one of the pool.
    @raise Invalid_argument if it is not positive. *)

(** How many connections are in which state, at one moment. One that is being
    closed is in none of them. *)
type stats = {
  idle : int;  (** Open and not lent. *)
  lent : int;  (** In use by a caller of {!use}. *)
  opening : int;  (** [connect] is running. *)
  waiting : int;  (** Callers of {!use} that have no connection yet. *)
}

val stats : ('conn, 'err) t -> stats

val pp_error : (Format.formatter -> 'err -> unit) -> Format.formatter -> 'err error -> unit
(** [pp_error pp_connect_error] prints an error for a log. *)
