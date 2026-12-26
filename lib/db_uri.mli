(** Addresses of databases, [scheme://user:password@host:port/name].

    The parser of URIs accepts every text. If the password has a character that
    an address must not have in that place, it reads the user name as the host,
    and the password as a port, a path, a query or a fragment.

    Internal to {!Db}. *)

val of_string : string -> (Uri.t, [> `Connect_rejected of Caqti_error.connection_error ]) result
(** An address without a scheme, or one that was read as something else than it
    is, gives an error. It must not reach a driver: the client library and the
    server repeat parts of it in their messages. The error holds the scheme
    alone. *)

val safe : Uri.t -> Uri.t
(** See {!Db.safe_uri}. *)

val to_log : Uri.t -> string
(** [safe] as the start of a message, or nothing if nothing is safe. *)
