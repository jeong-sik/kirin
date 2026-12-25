(** One connection to a database, with the rules that Caqti leaves to its user:
    what a cancellation, a time limit, a lost connection and an exception do to
    the connection and to an open transaction.

    Internal to {!Db}, which lends a session to one caller at a time. A session
    may move from one domain to another, but only one may use it at a time. *)

type t

type server = Postgresql | Sqlite | Other

val server_of_uri : Uri.t -> server
(** What the scheme of the URI stands for. *)

type isolation = Read_committed | Repeatable_read | Serializable

module type CONNECTION = Caqti_eio.CONNECTION

val connect :
  sw:Eio.Switch.t ->
  env:Caqti_eio.stdenv ->
  connect_timeout:float ->
  statement_timeout:float ->
  prepared_statements:bool ->
  Uri.t ->
  (t, [> Caqti_error.load_or_connect ]) result
(** Open a connection that is closed when [sw] ends. *)

val connection : t -> (module CONNECTION)
(** What {!Db} gives to its caller. The differences from Caqti are described
    there. *)

val in_transaction :
  t ->
  ?isolation:isolation ->
  (unit -> ('a, ([> Caqti_error.call_or_retrieve ] as 'e)) result) ->
  ('a, 'e) result
(** Commit after [Ok], roll back after everything else.
    @raise Invalid_argument if the session is in a transaction already. *)

val transaction_is_open : t -> bool

val still_works : t -> bool
(** Whether the server answers. A session that answered less than a second ago
    is not asked. *)

val ping : t -> (unit, [> Caqti_error.call_or_retrieve ]) result
(** Ask the server for an answer, for [connect_timeout] at most. *)

val settle : t -> unit
(** Make the session fit for the next caller: roll back a transaction that is
    open, restore the time limit, and ask the server for an answer if the last
    statement failed. A session that cannot be made fit is not {!reusable}. *)

val reusable : t -> bool
(** [false] when the connection has to be closed. *)
