(** PostgreSQL and SQLite, through Caqti.

    {b Driver.} kirin links no database driver. Add the one you need to the
    [libraries] of your executable: [caqti-driver-postgresql] or
    [caqti-driver-sqlite3]. Other Caqti drivers can be used too, but kirin is
    not tested with them.

    {[
      let user_name =
        Kirin.Db.find_opt_req Kirin.Db.Type.int Kirin.Db.Type.string
          "SELECT name FROM users WHERE id = ?"

      let show_user db id =
        match Kirin.Db.use db (fun (module C) -> C.find_opt user_name id) with
        | Ok (Some name) -> Kirin.text name
        | Ok None -> Kirin.not_found ()
        | Error error ->
          Kirin.Logger.error "show_user: %s" (Kirin.Db.error_to_string error);
          Kirin.Response.make ~status:`Service_unavailable
            (`String (Kirin.Db.public_message error))

      (* In the main function of the server: *)
      let db =
        match
          Kirin.Db.connect ~sw ~env:(env :> Caqti_eio.stdenv) "postgresql://app@db.internal/shop"
        with
        | Ok db -> db
        | Error error -> failwith (Kirin.Db.error_to_string error)
    ]}

    {b Cancellation.} A statement that was sent runs to its end, also when the
    fiber that sent it is cancelled. The cancellation takes effect before the
    next statement, and an open transaction is rolled back. [statement_timeout]
    limits how long that takes. *)

(** {1 Connections} *)

type t
(** A database and the open connections to it. All domains may use it. *)

type config = {
  max_size : int;  (** The most connections open at one time. *)
  idle_timeout : float;
      (** A connection that nobody used for this long is closed. *)
  acquire_timeout : float;
      (** How long a caller waits for a free connection. *)
  connect_timeout : float;
      (** How long the server may take to accept a connection, or to answer when
          kirin asks whether a connection that was idle still works. *)
  statement_timeout : float;
      (** How long one statement may run. PostgreSQL stops the statement; if it
          does not answer, kirin gives up five seconds later and closes the
          connection. On SQLite this is how long a statement waits for another
          process that has locked the database. *)
  prepared_statements : bool;
      (** Let PostgreSQL keep the plan of each statement for the next time.
          Set it to [false] behind a proxy that gives every transaction another
          server connection, such as PgBouncer in transaction mode. kirin then
          sends no session settings either, so set the server's side of
          [statement_timeout] on the role: [ALTER ROLE app SET
          statement_timeout = '15s']. Every other Caqti program behind the
          proxy has to do without them too: a statement name that it leaves on a
          server connection can make opening a connection fail here. *)
}
(** Times are seconds, and [infinity] means no limit. They replace parameters
    with the same meaning in the URI. *)

val default_config : config
(** 10 connections, [idle_timeout] 300, [acquire_timeout] 10,
    [connect_timeout] 5, [statement_timeout] 15, with prepared statements.
    A request that waits for a connection and then runs one statement stays
    below the default [request_timeout] of the server. *)

type error =
  [ Caqti_error.t
  | `Pool_timeout  (** No connection came free within [acquire_timeout]. *)
  | `Pool_closed  (** The switch given to {!connect} has ended. *) ]
(** An error of [Caqti_error.t] comes from the database or its driver. To tell
    errors of a statement apart, use [Caqti_error.cause]:
    {[
      match Kirin.Db.use db (fun (module C) -> C.exec insert_user user) with
      | Ok () -> Kirin.text "Welcome"
      | Error (`Request_failed _ as error)
        when Caqti_error.cause error = `Unique_violation ->
        Kirin.Response.make ~status:`Conflict (`String "This name is taken")
      | Error error -> unavailable error
    ]} *)

val connect :
  sw:Eio.Switch.t -> env:Caqti_eio.stdenv -> ?config:config -> string -> (t, error) result
(** [connect ~sw ~env uri] opens one connection, so that a wrong address,
    password or driver shows here, and returns the database. Further
    connections are opened when they are needed. All of them are closed when
    [sw] ends; [sw] waits for the ones that are in use.

    Examples of [uri]: ["postgresql://user:password@host:5432/name"],
    ["sqlite3:/var/lib/app/data.db"], ["sqlite3::memory:"].

    PostgreSQL's client library connects with a blocking call. The other fibers
    of the domain that called [connect] stand still until the server accepts,
    refuses, or [connect_timeout] has passed for each address of the host. The
    timeout does not cover the lookup of the host name. An app that cannot
    accept this calls [connect] in a domain of its own; {!use} works from the
    others.

    SQLite gets one connection that stays open until [sw] ends, whatever
    [max_size] and [idle_timeout] say. An in-memory database lives as long as
    that connection.

    @raise Invalid_argument if [max_size < 1] or if a time is not positive
      ([acquire_timeout] may be 0). *)

val stats : t -> Pool.stats

type server = Postgresql | Sqlite | Other

val server : t -> server
(** What the scheme of the URI stands for. *)

val clock : t -> float Eio.Time.clock_ty Eio.Resource.t
(** The clock given to {!connect}. *)

(** {1 Statements} *)

(** A connection, as Caqti defines it, with these differences:

    - Between [start] and [commit] or [rollback], and in {!transaction}, another
      [start] raises [Invalid_argument].
    - A transaction that is started with [BEGIN] as a statement goes unnoticed.
      If it stays open, the next caller gets the connection with it.
    - [commit] returns the error of the server if a statement of the
      transaction failed and the server therefore stored nothing. PostgreSQL
      itself reports success in that case.
    - Some errors end the transaction in the database: on PostgreSQL an error of
      [commit], on SQLite for example a full disk. Until [rollback], further
      statements and [commit] then return an error. The databases themselves
      would store the statements without a transaction.
    - On SQLite a transaction takes the write lock when it starts, so another
      process cannot make it fail halfway.
    - [set_statement_timeout] lasts until the end of the transaction, or of
      {!use} when there is none. With [prepared_statements = false] it reaches
      the server only in a transaction. SQLite ignores it.
    - [fold_s] and [iter_s] read every row before they call the function, which
      may therefore use the connection itself.
    - The function given to [call] and the stream given to [populate] run
      while the statement does: a cancellation does not interrupt them, and the
      time limit includes them.
    - [disconnect] closes the connection when {!use} ends. Until then it goes
      on working. *)
module type CONNECTION = Caqti_eio.CONNECTION

type connection = (module CONNECTION)

val use : t -> (connection -> ('a, ([> error ] as 'e)) result) -> ('a, 'e) result
(** [use db f] calls [f] with a connection that no one else uses, and returns
    its result. A connection that was idle for more than a second is asked for
    an answer first, so a caller does not get one that died with a restarted
    server.

    [f] may return errors of its own next to those of {!type:error}.

    When [f] ends with a transaction open, in whatever way, the transaction is
    rolled back. Do not keep the connection after [f], and do not call [use] or
    {!transaction} inside [f] on the same [db]: with every connection taken by
    callers that wait for a second one, all of them wait until
    [acquire_timeout]; SQLite has only one.

    Settings that [f] makes with [SET] stay on the connection. Use [SET LOCAL]
    in a transaction.

    @raise Invalid_argument if [f] returns [Ok] and left a transaction open. *)

type isolation = Read_committed | Repeatable_read | Serializable

val transaction :
  t -> ?isolation:isolation -> (connection -> ('a, ([> error ] as 'e)) result) -> ('a, 'e) result
(** [transaction db f] is {!use} in a transaction. If [f] returns [Ok], the
    transaction is committed. If it returns [Error], raises or is cancelled, the
    transaction is rolled back.

    [Ok] means that the database stored the changes. An error of the commit
    itself leaves two cases: the server refused, or the connection broke before
    its answer came and nobody knows.

    [isolation] is for PostgreSQL, where the default is what the server is
    configured for. SQLite runs every transaction as [Serializable].

    [commit] and [rollback] of the connection raise [Invalid_argument] in
    [f]. *)

(** {1 Errors} *)

val error_to_string : [< error ] -> string
(** The error with its cause, for a log. It names the host and the statement,
    and no password. An error about a missing driver says which library to
    add. *)

val public_message : [< error ] -> string
(** One fixed sentence for each kind of error, for a response. It contains
    nothing about the database. *)

(** {1 Requests}

    A request holds one statement. With several, SQLite may run only one of them
    and report success, and PostgreSQL may run all of them and return an error:
    it depends on the version of Caqti and on [~oneshot]. {!Migrate} splits a
    script into its statements.

    Every connection keeps one prepared statement for each different SQL text. If
    a program builds its SQL text from data, so that there is no end to the
    different ones, make those requests with {!Infix} and [~oneshot:true]. *)

module Request = Caqti_request
module Type = Caqti_type
module Infix = Caqti_request.Infix

val exec_req : string -> (unit, unit, [ `Zero ]) Caqti_request.t
(** [exec_req sql] is a statement without parameters and rows. *)

val find_req : 'a Caqti_type.t -> 'b Caqti_type.t -> string -> ('a, 'b, [ `One ]) Caqti_request.t
(** [find_req parameters row sql] returns exactly one row. *)

val find_opt_req :
  'a Caqti_type.t -> 'b Caqti_type.t -> string -> ('a, 'b, [ `Zero | `One ]) Caqti_request.t
(** [find_opt_req parameters row sql] returns at most one row. *)

val collect_req :
  'a Caqti_type.t -> 'b Caqti_type.t -> string -> ('a, 'b, [ `Zero | `One | `Many ]) Caqti_request.t
(** [collect_req parameters row sql] returns any number of rows. *)

val ping_req : (unit, int, [ `One ]) Caqti_request.t
(** [SELECT 1]. *)

(** {1 Health check} *)

val health_check : t -> Health.check
(** [health_check db] is [Healthy] if a connection comes free and the database
    answers on it, both within [connect_timeout]. It can take twice that time,
    because a question that was sent is not interrupted. [Unhealthy] carries a
    fixed sentence; the cause is logged. *)

(** {1 URIs} *)

val safe_uri : Uri.t -> Uri.t
(** The URI without user, password and the parameters of libpq that hold a
    password, for a log. *)
