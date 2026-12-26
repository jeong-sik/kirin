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
        Kirin.Pool.create ~sw ~clock:(Eio.Stdenv.clock env) ~max_size:20
          (connect_to (Eio.Stdenv.net env) (`Tcp (Eio.Net.Ipaddr.V4.loopback, 9000)))
    ]}

    {b Who opens and closes.} Each connection has a fiber and a switch of its
    own, in the domain that called {!create}. [connect] runs there, and the
    connection is closed by ending that switch. A caller only borrows.

    {b Domains.} {!use} and {!stats} may be called from every domain. A
    connection is used by one domain at a time, but not always by the one that
    opened it. *)

type ('conn, 'err) t
(** A pool of ['conn]. ['err] is what [connect] returns when it fails. *)

type 'err error =
  | Timeout  (** No connection came free within [acquire_timeout] seconds. *)
  | Closed  (** The switch of the pool has ended. *)
  | Connect of 'err
      (** A new connection had to be opened for this caller, and [connect]
          returned this error. *)

val create :
  sw:Eio.Switch.t ->
  clock:_ Eio.Time.clock ->
  ?min_size:int ->
  ?max_size:int ->
  ?idle_timeout:float ->
  ?max_age:float ->
  ?acquire_timeout:float ->
  ?check:('conn -> bool) ->
  (sw:Eio.Switch.t -> ('conn, 'err) result) ->
  ('conn, 'err) t
(** [create ~sw ~clock connect] is a pool that lives as long as [sw].

    [connect ~sw:connection_sw] opens a connection and ties it to
    [connection_sw], which is not [sw]: the pool ends it to close the
    connection. A resource that takes no switch is tied with
    [Eio.Switch.on_release]. If [connect] raises, the caller that waits for the
    connection gets the exception. If a fiber that [connect] started on
    [connection_sw] fails later, the connection is not lent again.

    When [sw] ends, idle connections are closed, and callers that wait or come
    later get [Closed]. [sw] waits for the connections that are lent and closes
    each one when it comes back. The fibers of the pool are daemons: a pool
    does not keep [sw] from ending.

    All times are seconds on [clock], and [infinity] means never.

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
    @raise Invalid_argument if [max_size < 1], if [min_size] is not between 0
      and [max_size], if [idle_timeout] or [max_age] is not positive, or if
      [acquire_timeout] is negative. *)

val use : ('conn, 'err) t -> ('conn -> 'a) -> ('a, 'err error) result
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
    wait until [acquire_timeout]. *)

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
