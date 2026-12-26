(** Texts about the errors of Caqti, whose own texts can contain a password.

    Internal to {!Db}. *)

val to_string : [< Caqti_error.t ] -> string
(** See {!Db.error_to_string}. *)
