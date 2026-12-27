(** Running an operation that has been checked: section 6 of the GraphQL specification. *)

(** One answer. *)
type answer = {
  errors : Yojson.Safe.t list;  (** In the order in which they have happened. *)
  data : Yojson.Safe.t;
}

val to_json : answer -> Yojson.Safe.t

type 'ctx t =
  | Once of ('ctx -> answer)  (** A query or a mutation. *)
  | Again_and_again of ('ctx -> (Yojson.Safe.t -> unit) -> unit)
      (** A subscription: [subscribe ctx send] returns when it is over. An exception of [send]
          ends it and passes through. *)

(** [prepare schema kind selections] has read all arguments, and has called no resolver.
    [selections] are those that {!Validation.check} gives for [kind]. *)
val prepare : 'ctx Schema.t -> Graphql_parser.optype -> Selection.t list -> 'ctx t
