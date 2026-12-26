(** The one operation of a GraphQL document that a request asks for.

    What is checked here is what runs. The library [graphql] would choose the
    operation again, by rules of its own: of two with the same name it takes the
    last. *)

(** [read ?operation_name text] is the operation [operation_name], or the only one.
    Its fragments are written out: it has inline fragments in place of fragment
    spreads. That is an [Error] with a message for the client when

    - [text] is not a GraphQL document, or has more than {!max_length} bytes,
    - it is not clear which operation is meant,
    - a fragment is missing, contains itself, or is there twice,
    - the operation selects more than {!max_selections} fields and fragments. *)
val read : ?operation_name:string -> string -> (Graphql_parser.operation, string) result

(** 1,000,000. What is long, such as the text of an article, belongs into the
    variables. *)
val max_length : int

(** 5,000, with fragments written out. A document of 1 KB can select 2{^30} fields:
    each of its fragments has the next one twice. The usual query about a whole
    schema has fewer than 200. *)
val max_selections : int

(** Whether an operation from {!read} asks for [__schema] or [__type]. [__typename],
    which clients add to every selection, says nothing about the schema. *)
val asks_about_schema : Graphql_parser.operation -> bool
