(** The words after the status code. *)

(** [of_status status] is what the registry of IANA has for [status], and [None]
    when its code is not there. *)
val of_status : Http.Status.t -> string option
