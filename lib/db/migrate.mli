(** Changes to the schema of a database, each made once and in order.

    {[
      let migrations =
        Kirin_db.Migrate.[
          migration ~version:1 ~name:"create_users"
            ~up:"CREATE TABLE users (id INTEGER PRIMARY KEY, name TEXT NOT NULL);
                 CREATE INDEX users_by_name ON users (name);"
            ~down:"DROP TABLE users";
          migration ~version:2 ~name:"add_email"
            ~up:"ALTER TABLE users ADD COLUMN email TEXT"
            ~down:"ALTER TABLE users DROP COLUMN email";
        ]

      (* Before the server starts: *)
      let migrate db =
        match Kirin_db.Migrate.up db migrations with
        | Ok versions -> Kirin.Logger.info "%d migrations applied" (List.length versions)
        | Error { error = Newer_version version; _ } ->
          Kirin.Logger.warn "The database is at version %d already" version
        | Error failure -> failwith (Kirin_db.Migrate.failure_to_string failure)
    ]}

    {b Releases.} An instance of the old release can start on a database that the
    new one has changed already: while a deployment replaces one instance after
    the other, or when the new release is taken back. It then gets
    [Newer_version], and can go on, as here, if the change left it what it needs.
    For that, a release adds what it needs, and removes only what the release
    before it does not use any more. [Unknown_version] means that the list and
    the database have different histories, and is a reason to stop. So give a new
    migration a version above all others: a lower one looks like this to the old
    release.

    PostgreSQL and SQLite only. The applied versions are recorded in the table
    {!table_name}.

    {b Several processes} may call these functions at the same time, for example
    when two instances of an app start together. One of them works, and the
    others wait and then find the work done. On PostgreSQL they wait without a
    limit; use [Eio.Time.with_timeout] for one. On SQLite a process waits for one
    migration of another process for [statement_timeout] at most, see
    {!Kirin_db.config}, and then gets the error of the database.

    {b Time.} kirin sets no time limit for the statements of a script. On
    PostgreSQL, [SET LOCAL lock_timeout = '5s'] at the start of a script limits
    how long it waits for a table that others use. A [transaction_timeout] of the
    server applies to scripts too; [SET LOCAL transaction_timeout = 0] switches
    it off. A cancelled call returns after the statement that runs at that
    moment.

    {b Proxies.} Behind a proxy that shares server connections, such as
    PgBouncer in transaction mode, use a [db] that is connected to the server
    itself. A [SET] in a script would otherwise reach other clients. *)

(** {1 Migrations} *)

type migration = private {
  version : int;
  name : string;
  up : string;
  down : string;
  checksum : string;
  in_transaction : bool;
}

val migration : version:int -> name:string -> up:string -> down:string -> migration
(** [up] makes the change and [down] takes it back. Both are SQL scripts of any
    number of statements. Rows that a statement returns are ignored.

    kirin runs the script and records it in one transaction, so that a script
    that fails leaves nothing behind. A script cannot contain [BEGIN], [COMMIT]
    or [ROLLBACK]; savepoints are fine.

    On PostgreSQL the connection is closed after the script, so that nothing
    that the script changes with [SET] reaches the app. A value that [ALTER TYPE
    ... ADD VALUE] gives to an enum type can be used from the next migration on,
    not in the same script.

    On SQLite a script cannot contain three statements that SQLite refuses or
    ignores in a transaction: [VACUUM], [PRAGMA journal_mode = ...] and [PRAGMA
    foreign_keys = ...]. The last one matters if the app has switched foreign
    keys on, and a script replaces a table that others refer to: [DROP TABLE]
    deletes its rows first, and with them those that refer to them with [ON
    DELETE CASCADE]. Switch the keys off around {!val-up}, while nobody else uses
    the database:
    {[
      let set_foreign_keys db value =
        match
          Kirin_db.use db (fun (module C) ->
            C.exec (Kirin_db.exec_req ("PRAGMA foreign_keys = " ^ value)) ())
        with
        | Ok () -> ()
        | Error error -> failwith (Kirin_db.error_to_string error)

      let migrate_without_foreign_keys db =
        set_foreign_keys db "OFF";
        migrate db;
        set_foreign_keys db "ON"
    ]}
    [VACUUM] works in the same way. [PRAGMA journal_mode = WAL] returns a row, so
    it needs {!Kirin_db.find_req} in place of {!Kirin_db.exec_req}.

    Do not change [up] after it was applied somewhere, not even its indentation:
    {!val-up} compares its {!compute_checksum} with the recorded one. *)

val migration_with_checksum :
  version:int -> name:string -> up:string -> down:string -> checksum:string -> migration
(** For a script whose text had to change after it was applied, for example its
    comments. [checksum] is the recorded one, in the table {!table_name}. *)

val without_transaction : migration -> migration
(** For statements that PostgreSQL refuses in a transaction, such as
    [CREATE INDEX CONCURRENTLY]. The statements of both scripts take effect one
    by one, and the record is written after the last one. If a statement fails,
    the call is cancelled or the process ends in between, a part of the change
    stays in the database without a record, and the next {!up} runs the script
    from the start. So write a script that can run twice:

    {[
      Migrate.(
        without_transaction
          (migration ~version:3 ~name:"index_email"
             ~up:"DROP INDEX CONCURRENTLY IF EXISTS users_by_email;
                  CREATE INDEX CONCURRENTLY users_by_email ON users (email)"
             ~down:"DROP INDEX CONCURRENTLY IF EXISTS users_by_email"))
    ]}

    [CREATE INDEX CONCURRENTLY IF NOT EXISTS] is not enough: a build that failed
    leaves an index of that name that does not work.

    It takes a second connection, so [max_size] of the database has to be at
    least 2. On SQLite this is an error. *)

(** {1 Errors} *)

type error =
  | Database of Db.error  (** While reading what is applied. *)
  | Migration_failed of { version : int; error : Db.error }
  | Unsupported_database  (** Neither PostgreSQL nor SQLite. *)
  | Duplicate_version of int  (** Two migrations of the list have this version. *)
  | Changed_script of int
      (** This version was applied with another text of [up]. See
          {!migration_with_checksum}. *)
  | Newer_version of int
      (** Every migration of the list is applied, and others above them: a newer
          release has changed the database. This is the highest version. *)
  | Unknown_version of int
      (** This version is applied, and the list does not have it. The list has a
          higher one, or one that is not applied. *)
  | No_end of { version : int; line : int; opened_by : string }
      (** A quote or a comment of the script starts there and does not end. *)
  | Transaction_control of { version : int; line : int }
      (** The statement that starts there would start or end a transaction. *)
  | Outside_transaction of { version : int; line : int }
      (** SQLite refuses or ignores the statement that starts there, because a
          script runs in a transaction, see {!val-migration}. *)
  | Needs_postgresql of int  (** {!without_transaction} on SQLite. *)
  | Needs_two_connections of int  (** {!without_transaction} and [max_size = 1]. *)

type failure = {
  finished : int list;
      (** The versions that this call had applied or rolled back before the
          error, in the order of its work. They stay that way. *)
  error : error;
}

val error_to_string : error -> string
(** For a log. It can contain the statement that failed, and what the database
    says about it: also a password, if the script sets one. *)

val failure_to_string : failure -> string

(** {1 Work} *)

val up : Db.t -> migration list -> (int list, failure) result
(** [up db migrations] applies the migrations that are not applied yet, from the
    lowest version to the highest, and returns their versions. It does not
    matter whether a higher version is applied already.

    Before it changes anything, it checks the whole list: every error except
    [Database] and [Migration_failed] means that this call found it before its
    first migration, or that another process has changed what is applied in the
    meantime. *)

val mark_applied : Db.t -> up_to:int -> migration list -> (int list, error) result
(** [mark_applied db ~up_to migrations] records the migrations up to this version
    as applied without running them, and returns the versions that were not
    recorded before. It does not look whether the tables are there.

    This is for a database that got its tables in another way, and is done once,
    by hand: in the start of a server it would leave a new database without
    tables. {!val-up} then goes on from there. *)

type target =
  | Last of int  (** That many migrations, from the highest applied version. *)
  | Down_to of int  (** Every applied migration above this version. *)
  | All

val down : Db.t -> migration list -> target -> (int list, failure) result
(** [down db migrations target] rolls migrations back, from the highest version
    to the lowest, and returns their versions. [migrations] is the same list as
    for {!up}, with the same checks. An empty [down] script only removes the
    record.

    @raise Invalid_argument for [Last n] with a negative [n]. *)

type state =
  | Pending
  | Applied of string option  (** When, as the database writes it. *)
  | Changed of string option  (** Applied with another text of [up]. *)
  | Unknown of string option  (** Applied, and [migrations] does not have it. *)

type status = { version : int; name : string; state : state }

val status : Db.t -> migration list -> (status list, error) result
(** Every version of the list and of the database, from the lowest to the
    highest. It changes nothing and does not wait for a process that migrates. *)

val pp_status : status list -> string
(** One line for each version. *)

(** {1 Helpers} *)

val table_name : string
(** On PostgreSQL the table is found through the [search_path] of the
    connection. A table of kirin 2 has a [version] of type [INTEGER], which ends
    at 2147483647: [ALTER TABLE _kirin_migrations ALTER COLUMN version TYPE
    BIGINT] makes room for versions such as 20261225120000. *)

val compute_checksum : string -> string
(** MD5, as hexadecimal digits. *)

val sort_migrations : migration list -> migration list
(** By version, the lowest first. *)

val current_version_from_list : int list -> int option
(** The highest one. *)
