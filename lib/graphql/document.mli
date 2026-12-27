(** The one operation of a document that a request asks for. Its fragments are written out:
    what was in them stands in the place of each spread. *)

type selection =
  | Field of field
  | Fragment of fragment

and field = {
  key : string;  (** Its name in the answer: the alias, if there is one. *)
  name : string;
  arguments : (string * Graphql_parser.value) list;
  directives : Graphql_parser.directive list;
  below : selection list;  (** Empty when the document has no selection for it. *)
}

and fragment = {
  on : string option;  (** The type that it is for. *)
  directives : Graphql_parser.directive list;
  below : selection list;
}

type operation = {
  kind : Graphql_parser.optype;
  variables : Graphql_parser.variable_definition list;
  selections : selection list;
}

(** [read limits ?operation_name text] is the operation [operation_name], or the only one.
    It is an [Error] when

    - [text] is not a document of GraphQL, or is longer than [limits] allow,
    - it is not clear which operation is meant,
    - a fragment is missing, contains itself, or is there twice,
    - the operation has more fields, or more of them inside each other, than [limits] allow,
    - a directive stands at the operation or at a fragment that it uses. All directives that
      there are belong to fields and spreads. *)
val read : Limits.t -> ?operation_name:string -> string -> (operation, Refusal.t) result
