(* with
   type color = Red | Green
   type point = { x : float; y : float }
   type filter = { tag : string option; not : filter option }
   type message = { room : string; text : string }
   module Date : sig
     type t
     val to_iso8601 : t -> string
     val of_iso8601 : string -> t option
   end
   module Users : sig
     val find : 'pool -> string -> 'user option
     val all : 'pool -> 'user list
   end
   module Posts : sig
     val find : 'pool -> tag:string option -> author:string -> first:int -> 'post list
     val with_id : 'pool -> string -> 'post option
   end *)
(** A server for {{:https://spec.graphql.org/}GraphQL}: a schema whose resolvers are
    functions, and the routes that answer queries, mutations and subscriptions.

    {[
      open Kirin_graphql

      type user = { id : string; name : string }

      let user =
        obj "User"
          ~fields:
            [ field "id" ~typ:(non_null id) ~args:Arg.[] ~resolve:(fun _ user -> user.id);
              field "name" ~typ:(non_null string) ~args:Arg.[] ~resolve:(fun _ user -> user.name) ]

      let schema =
        schema
          [ field "user" ~typ:user
              ~args:Arg.[ arg "id" ~typ:(non_null id) ]
              ~resolve:(fun info () id -> Users.find info.ctx id) ]

      let start pool =
        Kirin.start (Kirin.router (routes "/graphql" schema ~context:(fun _ -> pool)))
    ]}

    An operation is checked against the schema before anything runs: its fields, arguments,
    fragments and variables. So a request that is refused has changed nothing. What is
    checked, and what is not, is in [docs/API.md].

    The fields of an object are resolved one after the other, in the order of the document,
    in the fiber of the request. *)

(** {1 Errors} *)

(** Why a resolver has no value. The client gets it in the [errors] of the answer, with the
    [path] of the field. *)
type error

(** [error message] is an error with a text for people.

    [code] is what programs look at, such as ["NOT_FOUND"]: [extensions.code] in the answer.
    [extensions] are more values for them. *)
val error : ?code:string -> ?extensions:(string * Yojson.Safe.t) list -> string -> error

(** {1 Types} *)

(** A type of the schema for values that are an ['a], see the functions below. Each type can
    be null, until {!non_null} says that it is not:
    {v
    string                      String       string option
    non_null string             String!      string
    list (non_null string)      [String!]    string list option
    v}

    ['ctx] is what all resolvers know about a request, see {!routes}.

    Two types can have one name only when they are the same, such as an {!enum} and an
    {!Arg.enum} with the same values. {!val-schema} looks at that. *)
type ('ctx, 'a) typ

(** The text has to be UTF-8. *)
val string : ('ctx, string option) typ

(** An [Int] of GraphQL has 32 bits, because clients in other languages read no more. Larger
    numbers can be a {!float}, an {!id} or a {!scalar} of their own. *)
val int : ('ctx, int option) typ

(** Neither [nan] nor infinite: JSON does not have these. *)
val float : ('ctx, float option) typ

val bool : ('ctx, bool option) typ

(** An [ID]: a text that only programs read. *)
val id : ('ctx, string option) typ

(** @raise Invalid_argument for a type that is never null already. *)
val non_null : ('ctx, 'a option) typ -> ('ctx, 'a) typ

val list : ('ctx, 'a) typ -> ('ctx, 'a list option) typ

(** [scalar name ~coerce] is a type of its own without fields:
    {[ let date = scalar "Date" ~coerce:(fun day -> `String (Date.to_iso8601 day)) ]} *)
val scalar :
  ?doc:string -> string -> coerce:('a -> Yojson.Safe.t) -> ('ctx, 'a option) typ

type 'a enum_value

(** [enum_value name ~value] is one of the values of an enum. They are compared with [=].
    [deprecated] tells clients why they should not use it any more, and what to use. *)
val enum_value : ?doc:string -> ?deprecated:string -> string -> value:'a -> 'a enum_value

(** {[
      let color =
        enum "Color" ~values:[ enum_value "RED" ~value:Red; enum_value "GREEN" ~value:Green ]
    ]} *)
val enum : ?doc:string -> string -> values:'a enum_value list -> ('ctx, 'a option) typ

(** {1 Arguments} *)

(** What a field takes. The arguments are a list, and the resolver gets their values in the
    same order:
    {[
      field "posts"
        ~typ:(non_null (list (non_null post)))
        ~args:
          Arg.[
            arg "tag" ~typ:string;                    (* tag: String         string option *)
            arg "author" ~typ:(non_null id);          (* author: ID!         string *)
            arg' "first" ~typ:int ~default:(`Int 20)  (* first: Int! = 20    int *)
          ]
        ~resolve:(fun info () tag author first -> Posts.find info.ctx ~tag ~author ~first)
    ]} *)
module Arg : sig
  (** A value as the client has sent it. A variable comes as JSON. So it has no [`Enum], and
      an integer may be written as [1.0], which is an [`Int] here too. *)
  type value =
    [ `Null
    | `Int of int
    | `Float of float
    | `String of string
    | `Bool of bool
    | `Enum of string
    | `List of value list
    | `Assoc of (string * value) list ]

  (** The type of an argument whose values are an ['a]. *)
  type 'a arg_typ

  type 'a arg

  (** Arguments for a function ['f] that takes their values and gives an ['r]. *)
  type ('r, 'f) arg_list =
    | [] : ('r, 'r) arg_list
    | ( :: ) : 'a arg * ('r, 'f) arg_list -> ('r, 'a -> 'f) arg_list

  (** When the type can be null, the client may leave the argument out. Then the value is
      [None], as for [null]. *)
  val arg : ?doc:string -> string -> typ:'a arg_typ -> 'a arg

  (** An argument with a value for clients that leave it out. It is never null, and the schema
      says so: [first: Int! = 20]. *)
  val arg' : ?doc:string -> string -> typ:'a option arg_typ -> default:value -> 'a arg

  val string : string option arg_typ

  (** Of 32 bits, see {!Kirin_graphql.int}. *)
  val int : int option arg_typ

  (** Takes an integer as well. *)
  val float : float option arg_typ

  val bool : bool option arg_typ

  (** Takes an integer as well, and gives it as text. *)
  val id : string option arg_typ

  (** @raise Invalid_argument for a type that is never null already. *)
  val non_null : 'a option arg_typ -> 'a arg_typ

  (** A single value counts as a list of one. *)
  val list : 'a arg_typ -> 'a list option arg_typ

  (** [scalar name ~coerce] reads a value that is not [`Null]:
      {[
        let date =
          Arg.scalar "Date" ~coerce:(function
            | `String text -> Option.to_result (Date.of_iso8601 text) ~none:"there is no such day"
            | _ -> Error "a date is a text, such as \"2026-12-24\"")
      ]}
      The client gets the text of an [Error]. [coerce] is called several times for a value,
      and before it is certain that the operation runs. So it should only look at the value. *)
  val scalar : ?doc:string -> string -> coerce:(value -> ('a, string) result) -> 'a option arg_typ

  val enum : ?doc:string -> string -> values:'a enum_value list -> 'a option arg_typ

  (** [obj name ~fields ~coerce] is an object with fields of its own, and [coerce] makes one
      value of theirs:
      {[
        let point =
          Arg.(obj "PointInput"
            ~fields:[ arg "x" ~typ:(non_null float); arg "y" ~typ:(non_null float) ]
            ~coerce:(fun x y -> { x; y }))
      ]}
      [coerce] is called as for {!scalar}. *)
  val obj :
    ?doc:string -> string -> fields:('a, 'f) arg_list -> coerce:'f -> 'a option arg_typ

  type 'a fixpoint = {
    obj :
      'b 'f.
      ?doc:string -> string -> fields:('a -> ('b, 'f) arg_list) -> coerce:'f -> 'b option arg_typ;
  }

  (** For objects that contain themselves:
      {[
        let filter =
          Arg.(fix (fun recursive ->
            recursive.obj "Filter"
              ~fields:(fun filter -> [ arg "tag" ~typ:string; arg "not" ~typ:filter ])
              ~coerce:(fun tag not -> { tag; not })))
      ]} *)
  val fix : ('a fixpoint -> 'a) -> 'a
end

(** {1 Objects} *)

(** What a resolver gets besides its object and its arguments. *)
type 'ctx info = {
  ctx : 'ctx;  (** What [context] has made of the request, see {!routes}. *)
  wants : string list -> bool;
      (** [wants [ "author"; "name" ]] is [true] when the client asks for [author { name }]
          below this field. A resolver that looks can load with one query what the resolvers
          below it would load with one query each. *)
}

(** A field of an object that is an ['src]. *)
type ('ctx, 'src) field

(** [field name ~typ ~args ~resolve] is a field with the value [resolve info src], which also
    gets the values of [args]. [deprecated] is the same as for {!val-enum_value}.

    When [resolve] raises an exception, the log has it with the name of the field, and the
    client gets the error [Internal server error] with the code [INTERNAL_SERVER_ERROR]. The
    field is null then, and the other fields still have their values. When its type cannot be
    null, the object around it becomes null, or the next one around that which can. When the
    client leaves, [resolve] is cancelled as Eio does it. *)
val field :
  ?doc:string ->
  ?deprecated:string ->
  string ->
  typ:('ctx, 'a) typ ->
  args:('a, 'f) Arg.arg_list ->
  resolve:('ctx info -> 'src -> 'f) ->
  ('ctx, 'src) field

(** The same for a resolver that can say why it has no value:
    {[
      io_field "post" ~typ:post
        ~args:Arg.[ arg "id" ~typ:(non_null id) ]
        ~resolve:(fun info () id ->
          match Posts.with_id info.ctx id with
          | Some _ as post -> Ok post
          | None -> Error (error ~code:"NOT_FOUND" "There is no such post"))
    ]} *)
val io_field :
  ?doc:string ->
  ?deprecated:string ->
  string ->
  typ:('ctx, 'a) typ ->
  args:(('a, error) result, 'f) Arg.arg_list ->
  resolve:('ctx info -> 'src -> 'f) ->
  ('ctx, 'src) field

val obj : ?doc:string -> string -> fields:('ctx, 'src) field list -> ('ctx, 'src option) typ

(** {1 One of several objects}

    The value of a field can be one of several objects. Then the type is a {!union}, or an
    {!val-interface} when they have fields in common. {!add_type} says which objects they are:
    {[
      let pet : (_, [ `Pet ]) abstract_typ =
        interface "Pet" ~fields:(fun _ ->
          [ abstract_field "name" ~typ:(non_null string) ~args:Arg.[] ])

      let cat_as_pet = add_type pet cat
      let dog_as_pet = add_type pet dog

      let pets =
        field "pets"
          ~typ:(non_null (list (non_null pet)))
          ~args:Arg.[]
          ~resolve:(fun _ () -> [ cat_as_pet tom; dog_as_pet rex ])
    ]} *)

(** A cat or a dog for a field that has a [Pet]. ['a] is only a mark, such as [[ `Pet ]]
    above. With a mark of its own for each union and interface, the compiler finds the value
    of another one. *)
type ('ctx, 'a) abstract_value

type ('ctx, 'a) abstract_typ = ('ctx, ('ctx, 'a) abstract_value option) typ

val union : ?doc:string -> string -> ('ctx, 'a) abstract_typ

(** A field that all objects of an interface have. *)
type abstract_field

val abstract_field :
  ?doc:string ->
  ?deprecated:string ->
  string ->
  typ:('ctx, 'a) typ ->
  args:('a, 'f) Arg.arg_list ->
  abstract_field

(** Each object needs these fields, with the same arguments, and with the same types or with
    types that promise more. [fields] gets the interface itself, for a field that leads to
    another one of its objects. *)
val interface :
  ?doc:string ->
  string ->
  fields:(('ctx, 'a) abstract_typ -> abstract_field list) ->
  ('ctx, 'a) abstract_typ

(** [add_type abstract obj] adds the object [obj] to the union or the interface [abstract], and
    is the function that makes a value of it.
    @raise Invalid_argument if they are other types, or if [abstract] is in a {!val-schema}
    already. *)
val add_type :
  ('ctx, 'a) abstract_typ -> ('ctx, 'src option) typ -> 'src -> ('ctx, 'a) abstract_value

(** {1 Objects that lead to themselves} *)

type 'a fixpoint = {
  obj :
    'ctx 'src.
    ?doc:string -> string -> fields:('a -> ('ctx, 'src) field list) -> ('ctx, 'src option) typ;
  interface :
    'ctx 'b.
    ?doc:string -> string -> fields:('a -> abstract_field list) -> ('ctx, 'b) abstract_typ;
}

(** [fix f] is the result of [f], and the fields of its objects get this result too:
    {[
      let user, post =
        fix (fun recursive ->
          ( recursive.obj "User" ~fields:(fun (_, post) ->
              [ field "posts" ~typ:(list (non_null post)) ~args:Arg.[] ~resolve:posts_of ]),
            recursive.obj "Post" ~fields:(fun (user, _) ->
              [ field "author" ~typ:(non_null user) ~args:Arg.[] ~resolve:author_of ]) ))
    ]} *)
val fix : ('a fixpoint -> 'a) -> 'a

(** {1 Subscriptions} *)

(** A field whose value comes again and again. *)
type 'ctx subscription_field

(** [resolve info] gets the values of [args], and then a function [send]. It runs as long as
    the subscription, and each [send value] gives the client one more answer. The
    subscription is over when it returns: with [Ok ()], or with an [Error] that the client
    gets as the last answer. For what is published in a {!Kirin.Hub}:
    {[
      subscription_field "messageAdded" ~typ:(non_null message)
        ~args:Arg.[ arg "room" ~typ:(non_null id) ]
        ~resolve:(fun _ room send ->
          let messages = Kirin.Hub.subscribe hub in
          let rec go_on () =
            match Kirin.Hub.next messages with
            | Message message ->
              if message.room = room then send message;
              go_on ()
            | Missed _ -> Error (error ~code:"MISSED_MESSAGES" "Load the room again")
            | Closed -> Ok ()
          in
          go_on ())
    ]}

    [send] returns when the connection has taken the answer, so a slow client makes
    [resolve] wait. When the client leaves, and when the server stops, [resolve] is cancelled
    as Eio does it. An exception ends the subscription, and is otherwise the same as for
    {!val-field}. *)
val subscription_field :
  ?doc:string ->
  ?deprecated:string ->
  string ->
  typ:('ctx, 'a) typ ->
  args:(('a -> unit) -> (unit, error) result, 'f) Arg.arg_list ->
  resolve:('ctx info -> 'f) ->
  'ctx subscription_field

(** {1 The schema} *)

type 'ctx schema

(** [schema fields] can be asked for [fields]. They, the [mutations] and the [subscriptions]
    are the fields of the types [Query], [Mutation] and [Subscription]. A schema never changes,
    and all domains can use it.
    @raise Invalid_argument if the types do not fit together, and says where: a name that
    GraphQL does not allow or that two different types have, an object without fields or
    without those of its interface, a default that does not fit its type. *)
val schema :
  ?mutations:('ctx, unit) field list ->
  ?subscriptions:'ctx subscription_field list ->
  ('ctx, unit) field list ->
  'ctx schema

(** {1 HTTP} *)

(** What a client may ask for in one request. A document of 1 KB can select 2{^30} fields,
    because each of its fragments can have the next one twice. So fields are counted with the
    fragments written out. *)
type limits = {
  bytes : int;  (** Of the document. What is long belongs into the variables. *)
  fields : int;  (** Fields and fragments of the operation. *)
  nesting : int;
      (** Fields and fragments inside each other. Lists in lists multiply what a request
          costs, so an application with long lists may want fewer. *)
  batch : int;
      (** Requests in one array. Some clients send these, and no specification has them. With 0
          an array is refused. *)
}

(** 1,000,000 bytes, 5,000 fields, 200 inside each other, no arrays. *)
val default_limits : limits

(** [routes path ~context schema] are the routes for GET and POST at [path], as
    {{:https://http-spec.graphql.org/}GraphQL over HTTP} describes them.

    [context req] is called once for each request that is about to run. Its result is
    [info.ctx] for all resolvers: who asks, the pool of the database, what they load for each
    other.

    The answers to a subscription are server-sent events, as in the
    {{:https://github.com/enisdenjo/graphql-sse/blob/master/PROTOCOL.md}distinct connections mode}
    of graphql-sse. There is nothing for WebSockets.

    A mutation has to be a POST, and a POST needs the Content-Type [application/json]. So a page
    of another site cannot change something in the name of a user whose browser has a cookie.

    With [~introspection:false] nobody can ask for [__schema] and [__type]. *)
val routes :
  ?limits:limits ->
  ?introspection:bool ->
  context:(Kirin.Request.t -> 'ctx) ->
  string ->
  'ctx schema ->
  Kirin.Router.route list

(** What the two {!routes} call, for a schema that depends on the request or for only one of
    the two methods. It answers every other method with 405. *)
val handler :
  ?limits:limits ->
  ?introspection:bool ->
  context:(Kirin.Request.t -> 'ctx) ->
  'ctx schema ->
  Kirin.Request.t ->
  Kirin.Response.t

(** {1 Without HTTP} *)

(** [execute ~ctx schema document] is the answer to a query or a mutation, with [data],
    [errors] or both: for a page that the server makes, and for tests. A subscription has many
    answers, so it is refused. *)
val execute :
  ?limits:limits ->
  ?variables:(string * Yojson.Safe.t) list ->
  ?operation_name:string ->
  ctx:'ctx ->
  'ctx schema ->
  string ->
  Yojson.Safe.t

(** {1 Relay} *)

(** What the client {{:https://relay.dev/docs/guides/graphql-server-specification/}Relay}
    expects from a server: ids that lead to every object, and lists that come in pages. Other
    clients know these conventions as well. *)
module Relay : sig
  (** {1 Ids} *)

  (** [to_global_id "User" "7"] is an id that no object of another type has. It hides nothing:
      everybody can take it apart, and make another one. *)
  val to_global_id : string -> string -> string

  (** The type and the id in it, or [None] for a text that does not have both. *)
  val from_global_id : string -> (string * string) option

  (** [node_definitions ()] is the interface [Node], which is for {!add_type}, and the field
      [node(id: ID!): Node] for a function that finds an object by its id. *)
  val node_definitions :
    unit ->
    ('ctx, unit) abstract_typ
    * (('ctx info -> string -> ('ctx, unit) abstract_value option) -> ('ctx, unit) field)

  (** {1 Pages} *)

  type page_info = {
    has_next_page : bool;
    has_previous_page : bool;
    start_cursor : string option;
    end_cursor : string option;
  }

  type 'node edge = {
    cursor : string;
    node : 'node;
  }

  (** One page. *)
  type 'node connection = {
    edges : 'node edge list;
    page_info : page_info;
    total_count : int option;
  }

  (** The type [PageInfo], for a connection with fields of its own. *)
  val page_info_type : unit -> ('ctx, page_info option) typ

  (** [connection_definitions "User" user] are the types [UserConnection] and [UserEdge]. *)
  val connection_definitions :
    string ->
    ('ctx, 'node option) typ ->
    ('ctx, 'node connection option) typ * ('ctx, 'node edge option) typ

  (** [first], [after], [last] and [before]. *)
  val args :
    unit ->
    ('r, int option -> string option -> int option -> string option -> 'r) Arg.arg_list

  type connection_args = {
    first : int option;
    after : string option;
    last : int option;
    before : string option;
  }

  (** Their values, in this order. *)
  val get_args :
    int option -> string option -> int option -> string option -> connection_args

  (** Why {!connection_from_list} has no page. *)
  type connection_error =
    | Malformed_cursor of string  (** This module has not made it. *)
    | Cursor_out_of_range of int
        (** No edge has this index. The list may have been longer when the client got it. *)
    | Negative_first of int
    | Negative_last of int

  (** With the code [BAD_USER_INPUT]. The message does not repeat the cursor. *)
  val to_error : connection_error -> error

  (** 1000 *)
  val default_max_page_size : int

  (** [connection_from_list list args] is the page of [list] that [args] ask for:
      {[
        io_field "users" ~typ:(non_null user_connection)
          ~args:(Relay.args ())
          ~resolve:(fun info () first after last before ->
            Relay.(
              connection_from_list (Users.all info.ctx) (get_args first after last before)
              |> Result.map_error to_error))
      ]}
      A cursor is an index in [list]. When the list is long or changes often, let the database
      find the page, with cursors of your own.

      A page has at most [max_page_size] edges when the client says [first] or [last].
      [total_count] is the length of [list], unless it is given.
      @raise Invalid_argument if [max_page_size] is less than 1. *)
  val connection_from_list :
    ?max_page_size:int ->
    ?total_count:int ->
    'node list ->
    connection_args ->
    ('node connection, connection_error) result
end
