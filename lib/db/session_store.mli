(** The sessions of [Kirin_auth.Session] in a table.

    {[
      let migrations = [ Kirin_db.Session_store.migration ~version:1 ]

      let logins db =
        Kirin_auth.Session.create ~store:(Kirin_db.Session_store.create db)
          ~idle:(30 * 60) ~lifetime:(12 * 60 * 60) ~to_json login "login"
    ]}

    @since 3.0.0
    @status stable *)

(** [create db] keeps the sessions in the table [kirin_sessions] of [db], which
    {!migration} makes. They survive a restart. Every new session removes some of
    those that have expired.

    All programs with this database share the table, so no two kinds of sessions
    among them may have the same purpose. Their servers need the right time: if the
    clock of one is wrong, sessions of all of them end too early or too late.

    Do not call the functions of [Kirin_auth.Session] inside
    {!Kirin_db.use} or {!Kirin_db.transaction} on the same [db]. Each of them takes a
    connection of its own, and would wait for it while yours is taken.

    If the server of PostgreSQL has a higher [default_transaction_isolation] than its
    own default, [read committed], a request that changes a session at the same time
    as another one can get a 503. *)
val create : Db.t -> Kirin_auth.Session_store.t

(** [migration ~version] makes the table for {!create}. [version] is its place among
    the migrations of the application. *)
val migration : version:int -> Migrate.migration
