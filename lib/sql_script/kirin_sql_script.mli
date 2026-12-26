(** Splits an SQL script into its statements, because a request of Caqti holds
    one. With several, SQLite may run only one of them and report success, and
    PostgreSQL may run all of them and return an error.

    Internal to [Kirin.Migrate]. *)

type dialect = Postgresql | Sqlite

type statement = private {
  sql : string;  (** Without the semicolon at its end. *)
  line : int;  (** Where it starts in the script. The first line is 1. *)
  words : string list;  (** Its first words, in lower case. *)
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
    [Ok []]. *)

val controls_transaction : statement -> bool
(** Whether it starts or ends a transaction. Savepoints do not. *)
