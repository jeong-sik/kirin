(** Where the sessions of {!Session} are kept.

    {!memory} keeps them in the process, and {!database} in PostgreSQL or SQLite.
    For another place, make a {!type-t} of four functions.

    @since 3.0.0
    @status stable *)

(** One session. *)
type entry = {
  value : string;  (** A JSON text. *)
  version : int;  (** Another one after every change of the data. *)
  expires_at : int;
      (** Seconds since 1970. The session has ended then, and the store may forget
          the entry. {!Session} looks at the time itself. *)
}

(** The functions of a store. Several domains may call them at the same time.

    A key is 64 hexadecimal digits, a SHA-256 of what the sessions are for and what
    the browser has. So nobody can open a session with a copy of the store.

    [Error why] means that the store cannot answer. The client then gets a 503,
    and [why] goes to the log. *)
type t = {
  find : string -> (entry option, string) result;
      (** It has to see what the other functions have done before, so it cannot ask
          a replica that is behind. *)
  add : now:int -> string -> entry -> (unit, string) result;
      (** Keep a new entry. This is also the time to forget entries that have
          expired [now], if nothing else does it. *)
  replace : string -> version:int -> entry -> (bool, string) result;
      (** Put an entry in the place of the one with this key and this [version].
          [false] if there is none. To look and to write has to be one step: when
          two calls come with the same version, one of them gets [false]. *)
  remove : string -> (unit, string) result;
      (** Forget the entry, if there is one. *)
}

(** [memory ()] keeps the sessions in the memory of this process: they end when it
    does, and another process does not know them. It can be made before the server
    starts.

    It keeps [max_sessions] at most (default 100_000). A new session then takes the
    place of the one that would expire first, and kirin logs a warning. When
    everybody can start a session, by putting something into a cart for example, a
    program can push all others out this way. Give the sessions of people who have
    logged in a store of their own.

    @raise Invalid_argument if [max_sessions] is not positive. *)
val memory : ?max_sessions:int -> unit -> t

(** [database db] keeps the sessions in the table [kirin_sessions] of [db], which
    {!migration} makes. They survive a restart. Every new session removes some of
    those that have expired.

    All programs with this database share the table, so no two kinds of sessions
    among them may have the same purpose. Their servers need the right time: if the
    clock of one is wrong, sessions of all of them end too early or too late.

    Do not call the functions of {!Session} inside {!Kirin.Db.use} or
    {!Kirin.Db.transaction} on the same [db]. Each of them takes a connection of its
    own, and would wait for it while yours is taken.

    If the server of PostgreSQL has a higher [default_transaction_isolation] than its
    own default, [read committed], a request that changes a session at the same time
    as another one can get a 503. *)
val database : Kirin.Db.t -> t

(** [migration ~version] makes the table for {!database}. [version] is its place
    among the migrations of the application. *)
val migration : version:int -> Kirin.Migrate.migration
