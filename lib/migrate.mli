(** Changes to the schema of a database, each made once and in order.

    {[
      let migrations =
        Kirin.Migrate.[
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
        match Kirin.Migrate.up db migrations with
        | Ok versions -> Kirin.Logger.info "%d migrations applied" (List.length versions)
        | Error failure -> failwith (Kirin.Migrate.failure_to_string failure)
    ]}

    PostgreSQL and SQLite only. The applied versions are recorded in the table
    {!table_name}.

    {b Several processes} may call these functions at the same time, for example
    when two instances of an app start together. One of them works, and the
    others wait and then find the work done. On PostgreSQL they wait without a
    limit; use [Eio.Time.with_timeout] for one. On SQLite a process waits for one
    migration of another process for [statement_timeout] at most, see
    {!Db.config}, and then gets the error of the database.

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
    or [ROLLBACK]; savepoints are fine. On SQLite, [PRAGMA foreign_keys] does
    nothing in a transaction, and so nothing in a migration.

    On PostgreSQL the connection is closed after the script, so that nothing
    that the script changes with [SET] reaches the app. [version] is at most
    2147483647 there: a date such as 20261225 fits, a date with the time does
    not.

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
      without_transaction
        (migration ~version:3 ~name:"index_email"
           ~up:"DROP INDEX CONCURRENTLY IF EXISTS users_by_email;
                CREATE INDEX CONCURRENTLY users_by_email ON users (email)"
           ~down:"DROP INDEX CONCURRENTLY IF EXISTS users_by_email")
    ]}

    [CREATE INDEX CONCURRENTLY IF NOT EXISTS] is not enough: a build that failed
    leaves an index of that name that does not work.

    It takes a second connection, so [max_size] of the database has to be at
    least 2. SQLite has no such statements, and there this is an error. *)

(** {1 Errors} *)

type error =
  | Database of Db.error  (** While reading what is applied. *)
  | Migration_failed of { version : int; error : Db.error }
  | Unsupported_database  (** Neither PostgreSQL nor SQLite. *)
  | Duplicate_version of int  (** Two migrations of the list have this version. *)
  | Changed_script of int
      (** This version was applied with another text of [up]. See
          {!migration_with_checksum}. *)
  | Unknown_version of int
      (** This version is applied, and the list does not have it. While a new
          release starts, an instance of the old one can meet this. *)
  | No_end of { version : int; line : int; opened_by : string }
      (** A quote or a comment of the script starts there and does not end. *)
  | Transaction_control of { version : int; line : int }
      (** The statement that starts there would start or end a transaction. *)
  | Needs_postgresql of int  (** {!without_transaction} on SQLite. *)

type failure = {
  finished : int list;
      (** The versions that this call had applied or rolled back before the
          error, in the order of its work. They stay that way. *)
  error : error;
}

val error_to_string : error -> string
(** For a log. It can contain SQL, and no password. *)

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
    connection. *)

val compute_checksum : string -> string
(** MD5, as hexadecimal digits. *)

val sort_migrations : migration list -> migration list
(** By version, the lowest first. *)

val current_version_from_list : int list -> int option
(** The highest one. *)
