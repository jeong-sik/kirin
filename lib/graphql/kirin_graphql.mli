(* with val schema : 'context Kirin_graphql.Schema.schema *)
(** Kirin GraphQL Integration

    Provides GraphQL API support for Kirin applications using
    ocaml-graphql-server with synchronous execution.

    @since 1.0.0
    @status stable

    {b Features:}
    - Schema-first development
    - HTTP endpoint for GET and POST
    - Built-in error handling and batched queries
    - Context passing for auth/request data *)

(** Global ids, connections and mutations as Relay expects them. *)
module Relay = Relay

(** {1 Re-exports from graphql library} *)

(** Schema module for building GraphQL schemas. *)
module Schema = Graphql.Schema

(** Argument definitions. *)
module Arg = Schema.Arg

(** {1 Kirin-style Schema Builders} *)

(** Create a non-null type. *)
val non_null : ('ctx, 'src option) Schema.typ -> ('ctx, 'src) Schema.typ

(** Create a list type. *)
val list : ('ctx, 'src) Schema.typ -> ('ctx, 'src list option) Schema.typ

(** String scalar type. *)
val string : ('ctx, string option) Schema.typ

(** Int scalar type. *)
val int : ('ctx, int option) Schema.typ

(** Float scalar type. *)
val float : ('ctx, float option) Schema.typ

(** Boolean scalar type. *)
val bool : ('ctx, bool option) Schema.typ

(** ID/GUID scalar type (serialized as string). *)
val id : ('ctx, string option) Schema.typ

(** [obj name ~fields] creates an object type. *)
val obj :
  ?doc:string ->
  string ->
  fields:('ctx, 'src) Schema.field list ->
  ('ctx, 'src option) Schema.typ

(** Create a field in an object type. *)
val field :
  ?doc:string ->
  ?deprecated:Schema.deprecated ->
  string ->
  typ:('ctx, 'a) Schema.typ ->
  args:('a, 'b) Arg.arg_list ->
  resolve:('ctx Schema.resolve_info -> 'src -> 'b) ->
  ('ctx, 'src) Schema.field

(** Create an async field (for IO operations). *)
val io_field :
  ?doc:string ->
  ?deprecated:Schema.deprecated ->
  string ->
  typ:('ctx, 'a) Schema.typ ->
  args:(('a, string) result, 'b) Arg.arg_list ->
  resolve:('ctx Schema.resolve_info -> 'src -> 'b) ->
  ('ctx, 'src) Schema.field

(** Create an interface type. *)
val interface :
  ?doc:string ->
  string ->
  fields:(('ctx, 'a) Schema.abstract_typ -> Schema.abstract_field list) ->
  ('ctx, 'a) Schema.abstract_typ

(** Create a union type. *)
val union : ?doc:string -> string -> ('ctx, 'a) Schema.abstract_typ

(** Create an enum type. *)
val enum :
  ?doc:string ->
  string ->
  values:'a Schema.enum_value list ->
  ('ctx, 'a option) Schema.typ

(** Create an enum value. *)
val enum_value :
  ?doc:string ->
  ?deprecated:Schema.deprecated ->
  string ->
  value:'a ->
  'a Schema.enum_value

(** Create a scalar type. *)
val scalar :
  ?doc:string ->
  string ->
  coerce:('a -> Yojson.Basic.t) ->
  ('ctx, 'a option) Schema.typ

(** {1 Schema Creation} *)

(** [schema ?mutations ?subscriptions query] creates a GraphQL schema. *)
val schema :
  ?mutations:('ctx, unit) Schema.field list ->
  ?subscriptions:'ctx Schema.subscription_field list ->
  ('ctx, unit) Schema.field list ->
  'ctx Schema.schema

(** Fix combinator for recursive types. *)
val fix :
  (('ctx, 'a option) Schema.typ Schema.fixpoint -> ('ctx, 'a option) Schema.typ) ->
  ('ctx, 'a option) Schema.typ

(** {1 HTTP Handlers} *)

(** GraphQL request body. *)
type graphql_request = {
  query : string;
  operation_name : string option;
  variables : Yojson.Safe.t option;
}

(** [parse_request body] parses a GraphQL request from a JSON body string.
    Returns [None] if the body is no JSON object, or its [query] or [operationName] is no
    text. Only [query] has to be there. [null] is as good as nothing. *)
val parse_request : string -> graphql_request option

(** [yojson_to_const_value json] converts Yojson.Safe.t to Graphql_parser.const_value.
    @raise Yojson.Json_error if [json] nests deeper than 64 levels. *)
val yojson_to_const_value : Yojson.Safe.t -> Graphql_parser.const_value

(** [convert_variables vars] converts variables to Graphql format.
    @raise Yojson.Json_error if [vars] is neither an object nor [null], or if a variable
    value nests deeper than 64 levels. *)
val convert_variables : Yojson.Safe.t option -> (string * Graphql_parser.const_value) list

(** [basic_to_safe json] converts Yojson.Basic.t to Yojson.Safe.t. It is a
    type coercion and cannot fail. *)
val basic_to_safe : Yojson.Basic.t -> Yojson.Safe.t

(** [execute schema ~ctx ~query ?variables ?operation_name ()] executes the
    operation of [query] with that name, or its only one, whether it is a query or a
    mutation.
    Every [Error] is a GraphQL response object with an [errors] array:
    the graphql library's own errors (validation, and a resolver error
    that nulls [data]), [variables] that are no object or nest deeper than 64 levels, and a
    document that cannot be used. That is one that does not parse, that is not clear
    about its operation, that uses a fragment that is missing or contains itself, or that is
    too large.

    {b Too large} is a document with more than 1,000,000 bytes, and an operation with more
    than 5,000 fields and fragments, or more than 200 of them inside each other, when its
    fragments are written out. It is also one that keeps the library busy for too long,
    because it has too many fields next to each other or uses a large variable too often.
    5,000 fields of the operation itself are fine, and below one of them 800 next to each
    other, or 300 inside of five fragments: that work is there again for each object of a
    list. How often an expensive field is asked for, and how many lists are inside of each
    other, only the schema can limit. *)
val execute :
  'ctx Schema.schema ->
  ctx:'ctx ->
  query:string ->
  ?variables:Yojson.Safe.t ->
  ?operation_name:string ->
  unit ->
  [ `Response of Yojson.Basic.t
  | `Stream of Yojson.Basic.t Schema.response Seq.t ] Schema.response

(** [handler ~context schema] answers GraphQL requests, for a route of POST and one
    of GET:
    {[
      let answer = Kirin_graphql.handler schema ~context:user_of_request in
      Kirin.router [ Kirin.get "/graphql" answer; Kirin.post "/graphql" answer ]
    ]}

    [context req] is what the resolvers see as [info.ctx]. For a schema that needs
    nothing it is [ignore].

    A POST has the request as JSON in its body, a GET has [query], [operationName]
    and [variables] in its query string. Only a POST can run a mutation, any other
    method gets 405 for one. The [Content-Type] of a POST has to be [application/json],
    everything else gets 415: a form on another site can send a text that is JSON, with the
    cookies of a user, but it cannot say so. What cannot be executed gets 400, with the body
    that {!execute} describes, and so does a subscription.

    @param enable_introspection [false] answers a request for [__schema] or [__type]
      with 403. Default: [true]. *)
val handler :
  ?enable_introspection:bool ->
  context:(Kirin.Request.t -> 'ctx) ->
  'ctx Schema.schema ->
  Kirin.Request.t ->
  Kirin.Response.t

(** [playground_handler ?endpoint req] serves GraphQL Playground IDE HTML. *)
val playground_handler : ?endpoint:string -> Kirin.Request.t -> Kirin.Response.t

(** {1 Middleware} *)

(** [middleware ?path ?enable_introspection ~context schema] serves [schema] at [path]
    (default: "/graphql") as {!handler} does, and passes on what is for other paths.
    A GET without [query] gets the Playground.
    @param enable_introspection [false] turns the Playground off too. *)
val middleware :
  ?path:string ->
  ?enable_introspection:bool ->
  context:(Kirin.Request.t -> 'ctx) ->
  'ctx Schema.schema ->
  (Kirin.Request.t -> Kirin.Response.t) ->
  Kirin.Request.t ->
  Kirin.Response.t

(** {1 Subscription Support} *)

(** Subscription field constructor. *)
val subscription_field :
  ?doc:string ->
  ?deprecated:Schema.deprecated ->
  string ->
  typ:('ctx, 'out) Schema.typ ->
  args:(('out Seq.t, string) result, 'args) Arg.arg_list ->
  resolve:('ctx Schema.resolve_info -> 'args) ->
  'ctx Schema.subscription_field

(** {1 Error Helpers} *)

(** GraphQL error type. *)
type graphql_error = {
  message : string;
  locations : (int * int) list option;
  path : string list option;
}

(** [error_response ?status errors] creates a GraphQL error response. *)
val error_response : ?status:Http.Status.t -> graphql_error list -> Kirin.Response.t

(** [error message] creates a simple error. *)
val error : string -> graphql_error

(** [error_with_location message ~line ~column] creates error with location. *)
val error_with_location : string -> line:int -> column:int -> graphql_error

(** [error_with_path message path] creates error with path. *)
val error_with_path : string -> string list -> graphql_error

(** {1 Batched Queries} *)

(** [batched_handler ?max_batch ?enable_introspection ~context schema] is {!handler}, and
    answers a POST with an array of requests with the array of their responses. One that
    {!handler} would refuse has the errors in its place.
    @param max_batch Maximum number of queries in a single batch (default: 10).
      Returns 400 if exceeded. *)
val batched_handler :
  ?max_batch:int ->
  ?enable_introspection:bool ->
  context:(Kirin.Request.t -> 'ctx) ->
  'ctx Schema.schema ->
  Kirin.Request.t ->
  Kirin.Response.t
