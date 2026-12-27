(** Why a request is not run: something is wrong with it, or with a function of the
    application that has to read it. *)

type reason =
  | Unreadable  (** The document is not GraphQL. *)
  | No_operation  (** It is not clear which operation is meant. *)
  | Invalid  (** The operation does not fit the schema, or is too large. *)
  | Bad_variables  (** The variables do not fit the operation. *)
  | Broken  (** A function of the application has raised an exception. *)

type t = { reason : reason; error : Error.t }

(** {1 Inside of the checks}

    A check stops at the first problem, from however deep inside. *)

exception Refused of t

(** @raise Refused with this message for the client. *)
val refuse : reason -> ('a, unit, string, 'b) format4 -> 'a

(** @raise Refused with {!Error.internal}. *)
val broken : unit -> 'a

(** [catch check] is [Ok (check ())], or the [Error] when that raises {!Refused}. *)
val catch : (unit -> 'a) -> ('a, t) result
