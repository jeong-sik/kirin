(** PostgreSQL and SQLite, through Caqti.

    {b Driver.} kirin links no database driver. Add the one you need to the
    [libraries] of your executable: [caqti-driver-postgresql] or
    [caqti-driver-sqlite3]. [kirin.postgresql] is the first one together with
    what only PostgreSQL has. Other Caqti drivers can be used too, but kirin is
    not tested with them.

    {[
      let user_name =
        Kirin.Db.find_opt_req Kirin.Db.Type.int Kirin.Db.Type.string
          "SELECT name FROM users WHERE id = ?"

      let unavailable error =
        Kirin.Logger.error "%s" (Kirin.Db.error_to_string error);
        Kirin.Response.make ~status:`Service_unavailable
          (`String (Kirin.Db.public_message error))

      let show_user db id =
        match Kirin.Db.use db (fun (module C) -> C.find_opt user_name id) with
        | Ok (Some name) -> Kirin.text name
        | Ok None -> Kirin.not_found ()
        | Error error -> unavailable error

      (* In the main function of the server: *)
      let db =
        match Kirin.Db.connect ~sw ~env "postgresql://app@db.internal/shop" with
        | Ok db -> db
        | Error error -> failwith (Kirin.Db.error_to_string error)
    ]}

    {b Cancellation.} A statement that was sent runs to its end, also when the
    fiber that sent it is cancelled. The cancellation takes effect before the
    next statement, and an open transaction is rolled back. On PostgreSQL
    [statement_timeout] limits how long that takes; on SQLite nothing does. *)

(** {1 Connections} *)

type t
(** A database and the open connections to it. All domains may use it. *)

type config = {
  max_size : int;  (** The most connections open at one time. *)
  idle_timeout : float;
      (** A connection that nobody used for this long is closed. *)
  max_age : float;
      (** A connection that was opened this long ago is closed when nobody uses
          it. When a host name starts to stand for another server, the
          connections move there in this time, even if the old one goes on
          answering. *)
  acquire_timeout : float;
      (** How long a caller waits for a free connection. *)
  connect_timeout : float;
      (** How long the server may take to accept a connection, or to answer when
          kirin asks whether a connection that was idle still works. *)
  statement_timeout : float;
      (** How long one statement may run on PostgreSQL. The server stops it; if
          the server does not answer, kirin gives up five seconds later and
          closes the connection. On SQLite this is how long a statement waits
          for another process that has locked the database, and nothing limits
          how long it runs. *)
  prepared_statements : bool;
      (** Let PostgreSQL keep the plan of each statement for the next time.
          Set it to [false] behind a proxy that gives every transaction another
          server connection, such as PgBouncer in transaction mode. kirin then
          does not tell the server about [statement_timeout] either, because a
          setting would stay on a connection that others use. Set it on the
          role: [ALTER ROLE app SET statement_timeout = '15s']. Every other
          Caqti program behind the proxy has to do without prepared statements
          too: a statement name that it leaves on a server connection can make
          opening a connection fail here. *)
}
(** Times are seconds, and [infinity] means no limit. They replace parameters
    with the same meaning in the URI. *)

val default_config : config
(** 10 connections, [idle_timeout] 300, [max_age] 1800, [acquire_timeout] 10,
    [connect_timeout] 5, [statement_timeout] 15, with prepared statements.
    A request that waits for a connection and then runs one statement stays
    below the default [request_timeout] of the server. *)

type error =
  [ Caqti_error.t
  | `Pool_timeout
    (** No connection came free within [acquire_timeout], and none could be
        opened in that time. *)
  | `Pool_closed  (** The switch given to {!connect} has ended. *) ]
(** An error of [Caqti_error.t] comes from the database or its driver.
    [Caqti_error.cause] says which constraint a statement has violated:
    {[
      let register db name =
        match Kirin.Db.use db (fun (module C) -> C.exec insert_user name) with
        | Ok () -> Kirin.text "Welcome"
        | Error ((`Request_failed _ | `Response_failed _) as error)
          when Caqti_error.cause error = `Unique_violation ->
          Kirin.Response.make ~status:`Conflict (`String "This name is taken")
        | Error error -> unavailable error
    ]}
    On SQLite this works for a [UNIQUE] column or index. The driver does not
    know the code of a duplicate [PRIMARY KEY], and gives it the cause
    [`Integrity_constraint_violation__don't_match]. *)

val connect :
  sw:Eio.Switch.t ->
  env:< clock : _ Eio.Time.clock;
        domain_mgr : _ Eio.Domain_manager.t;
        mono_clock : _ Eio.Time.Mono.t;
        net : _ Eio.Net.t; .. > ->
  ?config:config -> string -> (t, error) result
(** [connect ~sw ~env uri] opens one connection, so that a wrong address,
    password or driver shows here, and returns the database. [env] is what
    [Eio_main.run] gives. Further connections are opened when they are needed.
    All of them are closed when [sw] ends; [sw] waits for the ones that are in
    use. After an error nothing stays open, and [connect] can be called again.

    {b Address.} ["postgresql://user:password@host:5432/name"],
    ["sqlite3:/var/lib/app/data.db"] or ["sqlite3::memory:"]. Special characters
    in the user name and the password have to be percent-encoded, which this
    does:
    {[
      let address password =
        let uri = Uri.of_string "postgresql://app@db.internal/shop" in
        Uri.to_string (Uri.with_password uri (Some password))
    ]}
    If a part of the password would be read as a host, a port or a path,
    [connect] returns an error and sends nothing. Parameters of libpq can
    follow, such as [?sslmode=require]. Several servers go there too:
    ["postgresql:///name?host=db1,db2&port=5432,5432"].

    {b PostgreSQL.} Its client library blocks the domain in which it connects.
    So kirin starts a domain that opens and closes the connections, and ends with
    [sw]. The fibers of the caller go on meanwhile, and statements run in the
    domain of their caller. The library tries each address of the host for
    [connect_timeout], and takes as long as it needs to look the host up.
    Connections are opened one after another. When that fails, every caller that
    waits at that moment gets the error. Drivers other than the two that kirin is
    tested with work in the same way.

    OCaml cannot fork a process that has started a domain, not even after the end
    of that domain. So with {!Cluster}, call [connect] in the function that every
    worker runs, and not before [Cluster.start]. {!Migrate.up} can run there too.

    {b SQLite} gets one connection that stays open until [sw] ends, whatever
    [max_size], [idle_timeout] and [max_age] say. An in-memory database lives as
    long as that connection. SQLite checks foreign keys only after [PRAGMA
    foreign_keys = ON], which an app sends with {!use} after [connect].

    @raise Invalid_argument if [max_size < 1] or if a time is not positive. *)

val stats : t -> Pool.stats

type server = Postgresql | Sqlite | Other

val server : t -> server
(** What the scheme of the URI stands for. *)

val clock : t -> Eio.Time.Mono.ty Eio.Resource.t
(** The monotonic clock given to {!connect}. *)

val max_size : t -> int
(** The one of the {!type:config}, or 1 for SQLite. *)

(** {1 Statements} *)

(** A connection, as Caqti defines it, with these differences:

    - Between [start] and [commit] or [rollback], and in {!transaction}, another
      [start] raises [Invalid_argument].
    - A request with [BEGIN], [COMMIT], [ROLLBACK] or another statement that
      starts or ends a transaction returns an error and is not sent, because
      kirin has to know whether a transaction is open. In one, savepoints are
      fine.
    - A request with several statements returns an error and is not sent either.
      Depending on the version of Caqti, SQLite would run only one of them and
      report success, and PostgreSQL would run all of them and return an error.
      Requests to other servers are sent as they are.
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
    - On SQLite the function given to [fold] runs in a system thread, where
      nothing of Eio works.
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

    [f] may return errors of its own next to those of {!type:error}, see
    {!transaction}.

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

    An error of its own is a way for [f] to end the transaction. In a pattern,
    [#Kirin.Db.error] stands for all the others:
    {[
      (* Takes the amount only if it is there. *)
      let withdraw =
        Kirin.Db.(find_opt_req Type.(t3 int int int) Type.int)
          "UPDATE accounts SET balance = balance - ? WHERE id = ? AND balance >= ? RETURNING id"

      let deposit =
        Kirin.Db.Infix.(Kirin.Db.Type.(t2 int int ->. unit))
          "UPDATE accounts SET balance = balance + ? WHERE id = ?"

      let transfer db ~from ~into amount =
        Kirin.Db.transaction db (fun (module C) ->
          match C.find_opt withdraw (amount, from, amount) with
          | Error error -> Error error
          | Ok None -> Error `Not_enough_money
          | Ok (Some _) -> C.exec deposit (amount, into))

      let pay db ~from ~into amount =
        match transfer db ~from ~into amount with
        | Ok () -> Kirin.text "Paid"
        | Error `Not_enough_money ->
          Kirin.Response.make ~status:`Conflict (`String "Not enough money")
        | Error (#Kirin.Db.error as error) -> unavailable error
    ]}

    [isolation] is for PostgreSQL, where the default is what the server is
    configured for. SQLite runs every transaction as [Serializable]. PostgreSQL
    may refuse a transaction at [Repeatable_read] or [Serializable] because of
    another one. It has to run again then; [Kirin_postgresql.sqlstate] in the
    library [kirin.postgresql] recognises this and has an example.

    [commit] and [rollback] of the connection raise [Invalid_argument] in
    [f]. *)

(** {1 Errors} *)

val error_to_string : [< error ] -> string
(** The error with its cause, for a log. It contains the address as {!safe_uri}
    gives it, the SQL text of the statement, and the message of the database,
    which can quote values of rows. An error about a missing driver says which
    library to add. *)

val public_message : [< error ] -> string
(** One fixed sentence for each kind of error, for a response. It contains
    nothing about the database. *)

(** {1 Requests}

    A request holds one statement, see {!CONNECTION}. {!Migrate} takes scripts of
    any length.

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
(** [health_check db] is [Healthy] if a connection comes free within
    [connect_timeout], and the database then answers within [connect_timeout].
    [Unhealthy] carries a fixed sentence; the cause is logged. *)

(** {1 URIs} *)

val safe_uri : Uri.t -> Uri.t
(** The part of an address that can go into a log, [scheme://host:port/name].

    Only the scheme is left if the address has another form. A character of the
    password that is not percent-encoded gives it one: then a part of the
    password looks like a port or a path. Without a scheme, nothing is left. The
    path of an SQLite database stays. *)
