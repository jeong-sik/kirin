(** The variables of an operation, with the values that a request has for them. *)

type variable = private {
  typ : Shape.typ;
  has_default : bool;  (** One that is not null. *)
  value : Input.value option;
      (** It fits [typ]. [None] when the request does not have it and there is no default. *)
  size : int;  (** See {!Budget.size}. *)
}

type t

(** [read shape definitions given] checks the definitions, and takes the values from [given].
    What is in [given] and has no definition is left out, as the specification says.
    @raise Refusal.Refused *)
val read :
  Shape.t -> Graphql_parser.variable_definition list -> (string * Yojson.Safe.t) list -> t

val find : t -> string -> variable option
