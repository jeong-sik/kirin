(** The one operation of a GraphQL document that a request asks for.

    What is checked here is what runs. The library [graphql] would choose the
    operation again, by rules of its own: of two with the same name it takes the
    last. *)

(** [read ?operation_name ~variables text] is the operation [operation_name], or the only
    one. Its fragments are written out: it has inline fragments in place of fragment
    spreads. That is an [Error] with a message for the client when

    - [text] is not a GraphQL document, or has more than {!max_length} bytes,
    - it is not clear which operation is meant,
    - a fragment is missing, contains itself, or is there twice,
    - the operation has more than {!max_selections} fields and fragments, or more than
      {!max_nesting} of them inside each other,
    - a value in it is nested deeper than {!max_value_nesting} levels,
    - it takes more steps than {!max_steps} or {!max_steps_below}.

    [variables] are those that the operation will get. *)
val read :
  ?operation_name:string ->
  variables:(string * Graphql_parser.const_value) list ->
  string ->
  (Graphql_parser.operation, string) result

(** 1,000,000. What is long, such as the text of an article, belongs into the
    variables. *)
val max_length : int

(** 5,000: fields, inline fragments and fragment spreads, with the fragments written out. A
    document of 1 KB can select 2{^30} fields: each of its fragments has the next one
    twice. The usual query about a whole schema has fewer than 200. *)
val max_selections : int

(** 200. The library calls itself for each level, and the stack of a connection stays as
    large as it was once. *)
val max_nesting : int

(** 64, for the same reason. *)
val max_value_nesting : int

(** {1 Steps}

    The number of fields does not say how long the library is busy, and nothing else gets a
    turn on this domain meanwhile. It compares the name of each field with all others next to
    it, again for every inline fragment around them: 3,000 fields in 150 nested fragments are
    679,273,500 comparisons. And it goes through the value of a variable each time that the
    variable is used: 5,000 uses of a list with 10,000 numbers are 50,000,000 numbers.

    One comparison is a step. A value counts as ten, once more for each list and object around
    it, and a field counts as ten, once more for each field around it: they are all in the
    [path] of an error. A text counts once more for every 64 bytes. The types are not known
    here, so fields for different types count together. *)

(** 20,000,000 for the fields of the operation itself, which are resolved once. That is enough
    for 5,000 of them, or for a list of 900,000 numbers. *)
val max_steps : int

(** 500,000 for all that is below them, together. The library needs that again for each object
    of a list. It is enough for 800 fields next to each other, or for 300 inside of five
    fragments. *)
val max_steps_below : int

(** Whether an operation from {!read} asks for [__schema] or [__type]. [__typename],
    which clients add to every selection, says nothing about the schema. *)
val asks_about_schema : Graphql_parser.operation -> bool
