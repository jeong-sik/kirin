(** Reads SQL as far as kirin has to know what it does to a transaction, and
    splits a script into its statements.

    Internal to [kirin-db]. *)

type dialect = Postgresql | Sqlite

type statement = private {
  sql : string;  (** Without the semicolon at its end. *)
  line : int;  (** Where it starts in the script. The first line is 1. *)
  words : string list;
      (** Its first words, in lower case. A quoted text is one, with its quotes. *)
}

type error = {
  line : int;
  opened_by : string;  (** The quote or comment that has no end. *)
}

val split : dialect -> string -> (statement list, error) result
(** Semicolons separate the statements, except those

    - in a string, a quoted name or a comment, as the dialect defines them,
    - in parentheses,
    - in the body of a [CREATE FUNCTION] or [CREATE PROCEDURE] of PostgreSQL
      between [BEGIN ATOMIC] and its [END],
    - in a [CREATE TRIGGER] of SQLite, which ends with a semicolon, [END] and
      another semicolon.

    The rules are the ones of [psql] and of SQLite's [sqlite3_complete]. A
    backslash means nothing in an ordinary string, as in PostgreSQL unless
    [standard_conforming_strings] is off. A script without statements gives
    [Ok []]. A byte order mark at the start is no part of the first one. *)

type kind =
  | Ordinary
  | Transaction_control  (** It starts or ends a transaction. *)
  | Savepoint  (** [SAVEPOINT]. Without a transaction, SQLite starts one. *)
  | Outside_transaction
      (** In a transaction SQLite refuses [VACUUM] and a new [PRAGMA
          journal_mode], and ignores a new [PRAGMA foreign_keys] without an
          error. *)

val kind : dialect -> statement -> kind

type request =
  | One of kind
  | Several
      (** SQLite may run only one of them and report success, and PostgreSQL
          may run all of them and return an error. It depends on the version of
          Caqti and on [~oneshot]. *)

val request : dialect -> string -> request
(** What the text of a request holds. A quote or a comment without an end is no
    error here, because the database has a message for that. Of a text without a
    semicolon only the first words are read. *)
