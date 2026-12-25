(** Texts about the errors of Caqti, whose own texts can contain a password.

    Internal to {!Db}. *)

val safe_uri : Uri.t -> Uri.t
(** See {!Db.safe_uri}. *)

val to_string : [< Caqti_error.t ] -> string
(** See {!Db.error_to_string}. *)
