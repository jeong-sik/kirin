(** The arguments that a document gives to a field or a directive, with the values of the
    variables in their places. *)

(** For one operation. All its arguments together have a {!Budget}. *)
type t

val make : Shape.t -> Variables.t -> t

(** [read t ~of_ known given reader] is what [given] is with the variables replaced, and what
    [reader] says about that. [known] are the arguments that there are, and [of_] names what
    has them, for the messages.
    @raise Refusal.Refused if [given] has something that is not in [known], or twice, if a
    variable is not defined or has a type that does not fit, and for the problem of [reader]. *)
val read :
  t ->
  of_:string ->
  Shape.argument list ->
  (string * Graphql_parser.value) list ->
  ((string * Input.value) list -> ('a, Input.problem) result) ->
  (string * Input.value) list * 'a
