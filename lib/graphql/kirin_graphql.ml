(** Kirin GraphQL Integration

    This module provides GraphQL API support for Kirin applications.
    It uses the ocaml-graphql-server library with synchronous execution,
    perfect for Eio's direct-style async.

    {b Features:}
    - Schema-first development
    - HTTP endpoint for GET and POST
    - Built-in error handling
    - Context passing for auth/request data

    {b Quick Example:}
    {[
      open Kirin_graphql

      let user_type = obj "User"
        ~fields:[
          field "id" ~typ:(non_null string)
            ~args:Arg.[] ~resolve:(fun _info user -> user.id);
          field "name" ~typ:(non_null string)
            ~args:Arg.[] ~resolve:(fun _info user -> user.name);
        ]

      let schema = schema [
        field "user" ~typ:user_type
          ~args:Arg.[arg "id" ~typ:(non_null Arg.string)]
          ~resolve:(fun _info () id -> find_user id)
      ]

      let answer = Kirin_graphql.handler schema ~context:ignore

      let routes = Kirin.router [ Kirin.get "/graphql" answer; Kirin.post "/graphql" answer ]
    ]}
*)

module Json = Kirin.Json
module Request = Kirin.Request
module Response = Kirin.Response
module Relay = Relay

(** {1 Re-exports from graphql library} *)

(** Schema module for building GraphQL schemas *)
module Schema = Graphql.Schema

(** Argument definitions *)
module Arg = Schema.Arg

(** {1 Kirin-style Schema Builders} *)

(** Create a non-null type *)
let non_null = Schema.non_null

(** Create a list type *)
let list = Schema.list

(** String scalar type *)
let string = Schema.string

(** Int scalar type *)
let int = Schema.int

(** Float scalar type *)
let float = Schema.float

(** Boolean scalar type *)
let bool = Schema.bool

(** ID/GUID scalar type (serialized as string) *)
let id = Schema.guid

(** Create an object type

    {[
      let user = obj "User" ~fields:[
        field "id" ~typ:(non_null string) ~args:Arg.[] ~resolve:(fun _ u -> u.id);
        field "name" ~typ:(non_null string) ~args:Arg.[] ~resolve:(fun _ u -> u.name);
      ]
    ]}
*)
let obj = Schema.obj

(** Create a field in an object type *)
let field = Schema.field

(** Create an async field (for IO operations) *)
let io_field = Schema.io_field

(** Create an interface type *)
let interface = Schema.interface

(** Create a union type *)
let union = Schema.union

(** Create an enum type

    {[
      let status_enum = enum "Status" ~values:[
        enum_value "ACTIVE" ~value:`Active;
        enum_value "INACTIVE" ~value:`Inactive;
      ]
    ]}
*)
let enum = Schema.enum

(** Create an enum value *)
let enum_value = Schema.enum_value

(** Create a scalar type *)
let scalar = Schema.scalar

(** {1 Schema Creation} *)

(** Create a GraphQL schema

    {[
      let schema = schema
        ~mutations:[
          field "createUser" ~typ:user_type
            ~args:Arg.[arg "name" ~typ:(non_null Arg.string)]
            ~resolve:(fun _ () name -> create_user name);
        ]
        [
          field "users" ~typ:(non_null (list (non_null user_type)))
            ~args:Arg.[] ~resolve:(fun _ () -> get_all_users ());
        ]
    ]}
*)
let schema ?mutations ?subscriptions query =
  Schema.schema
    ?mutations
    ?subscriptions
    query

(** Fix combinator for recursive types *)
let fix = Schema.fix

(** {1 HTTP Handlers} *)

(** GraphQL request body *)
type graphql_request = {
  query : string;
  operation_name : string option;
  variables : Yojson.Safe.t option;
}

let request_of_json : Yojson.Safe.t -> graphql_request option = function
  | `Assoc fields -> (
      (* [null] is as good as nothing. *)
      let field name = match List.assoc_opt name fields with Some `Null -> None | value -> value in
      let request query operation_name =
        Some { query; operation_name; variables = field "variables" }
      in
      match field "query", field "operationName" with
      | Some (`String query), None -> request query None
      | Some (`String query), Some (`String name) -> request query (Some name)
      | _ -> None)
  | _ -> None

let parse_request body = Option.bind (Result.to_option (Json.parse body)) request_of_json

(** Convert Yojson.Safe.t to Graphql_parser.const_value.
    @raise Yojson.Json_error if the value nests deeper than
           [Document.max_value_nesting]. [execute] turns it into [Error], so the
           HTTP handlers answer with a GraphQL error instead of raising. *)
let yojson_to_const_value (v : Yojson.Safe.t) : Graphql_parser.const_value =
  let rec walk depth value =
    if depth > Document.max_value_nesting then
      raise (Yojson.Json_error
               (Printf.sprintf "variables nested deeper than %d levels"
                  Document.max_value_nesting));
    match value with
    | `Null -> `Null
    | `Bool b -> `Bool b
    | `Int i -> `Int i
    | `Float f -> `Float f
    | `String s -> `String s
    | `List items -> `List (List.map (walk (depth + 1)) items)
    | `Assoc fields ->
      `Assoc (List.map (fun (k, v) -> (k, walk (depth + 1) v)) fields)
    | `Intlit s ->
      (* Attempt exact int conversion; fall back to float for large integers
         that exceed OCaml's native int range rather than silently mapping to 0. *)
      (match int_of_string_opt s with
       | Some i -> `Int i
       | None ->
         match float_of_string_opt s with
         | Some f -> `Float f
         | None -> `String s)
  in
  walk 0 v

(** Convert variables to Graphql format *)
let convert_variables (vars : Yojson.Safe.t option) : (string * Graphql_parser.const_value) list =
  match vars with
  | None | Some `Null -> []
  | Some (`Assoc pairs) ->
    List.map (fun (key, value) -> (key, yojson_to_const_value value)) pairs
  | Some _ -> raise (Yojson.Json_error "variables must be an object")

(** Convert Yojson.Basic.t to Yojson.Safe.t for response. Every
    constructor of [Yojson.Basic.t] is also a constructor of
    [Yojson.Safe.t], so this is a type coercion: no copy, no recursion,
    and no depth at which it can fail. A depth cap here would turn a
    legitimately deep result (a JSON scalar, a recursive object type)
    into an error the executor had already produced without trouble. *)
let basic_to_safe (v : Yojson.Basic.t) : Yojson.Safe.t = (v :> Yojson.Safe.t)

let request_error message : Yojson.Basic.t =
  `Assoc [("errors", `List [`Assoc [("message", `String message)]])]

(* The operation that a request asks for, and the variables for it. *)
let prepare { query; operation_name; variables } =
  match convert_variables variables with
  | exception Yojson.Json_error message -> Error message
  | variables ->
    Document.read ?operation_name ~variables query
    |> Result.map (fun operation -> (operation, variables))

let run schema ctx (operation, variables) =
  Schema.execute schema ctx ~variables [ Graphql_parser.Operation operation ]

let execute schema ~ctx ~query ?variables ?operation_name () =
  match prepare { query; operation_name; variables } with
  | Error message -> Error (request_error message)
  | Ok prepared -> run schema ctx prepared

(* The response of GraphQL, with the status that it has when it is not in a batch. *)
type answer = Http.Status.t * Yojson.Basic.t

let refuse ?(status = `Bad_request) message : answer = (status, request_error message)
let invalid_request = refuse "Invalid GraphQL request"
let introspection_is_off = refuse ~status:`Forbidden "Introspection is disabled"
let no_subscriptions = refuse "Subscriptions are not served over HTTP"

(* A form on another site can send a text that is JSON, with the cookies of a user, but it
   cannot say so. A script there can leave the type out, so that is refused as well. *)
let json_of_post req =
  if Request.media_type req <> Some "application/json" then
    Error
      (refuse ~status:`Unsupported_media_type
         "The Content-Type of a POST has to be application/json")
  else Result.map_error (fun _ -> invalid_request) (Json.parse (Request.body req))

(* The parameters of a GET, as the object that a POST has. One that is empty is as good as
   none. *)
let json_of_query req =
  let parameter name =
    match Request.query name req with
    | Some "" | None -> None
    | Some _ as value -> value
  in
  let text name = Option.fold (parameter name) ~none:`Null ~some:(fun value -> `String value) in
  match Option.fold (parameter "variables") ~none:(Ok `Null) ~some:Json.parse with
  | Error _ -> Error invalid_request
  | Ok variables ->
    Ok
      (`Assoc
         [ ("query", text "query"); ("operationName", text "operationName");
           ("variables", variables) ])

let json_of req = if Request.meth req = `POST then json_of_post req else json_of_query req

let answer ~enable_introspection ~context schema req json : answer =
  match Option.map prepare (request_of_json json) with
  | None -> invalid_request
  | Some (Error message) -> refuse message
  | Some (Ok ({ optype = Subscription; _ }, _)) -> no_subscriptions
  | Some (Ok ({ optype = Mutation; _ }, _)) when Request.meth req <> `POST ->
    (* Every other method has to leave things as they are. A link or an image on another
       site can send a GET with the cookies of a user. HEAD comes here too. *)
    refuse ~status:`Method_not_allowed "A mutation needs a POST"
  | Some (Ok (operation, _))
    when (not enable_introspection) && Document.asks_about_schema operation ->
    introspection_is_off
  | Some (Ok prepared) -> (
      match run schema (context req) prepared with
      | Ok (`Response data) -> (`OK, data)
      | Ok (`Stream _) -> no_subscriptions
      | Error response -> (`Bad_request, response))

let respond ((status, body) : answer) =
  let response = Response.json ~status (basic_to_safe body) in
  if status = `Method_not_allowed then Response.set_header "allow" "POST" response else response

let handler ?(enable_introspection = true) ~context schema req =
  match json_of req with
  | Error refusal -> respond refusal
  | Ok json -> respond (answer ~enable_introspection ~context schema req json)

(** GraphQL Playground HTML handler

    Serves the GraphQL Playground IDE for interactive query exploration.

    {[
      let routes = Kirin.router [
        Kirin.get "/graphql" (Kirin_graphql.playground_handler);
      ]
    ]}
*)
let playground_handler ?(endpoint = "/graphql") _req =
  let html = Printf.sprintf {|<!DOCTYPE html>
<html>
<head>
  <meta charset=utf-8/>
  <meta name="viewport" content="user-scalable=no, initial-scale=1.0, minimum-scale=1.0, maximum-scale=1.0, minimal-ui">
  <title>GraphQL Playground</title>
  <link rel="stylesheet" href="https://cdn.jsdelivr.net/npm/graphql-playground-react/build/static/css/index.css" />
  <script src="https://cdn.jsdelivr.net/npm/graphql-playground-react/build/static/js/middleware.js"></script>
</head>
<body>
  <div id="root">
    <style>
      body { margin: 0; overflow: hidden; }
      #root { height: 100vh; }
    </style>
  </div>
  <script>
    window.addEventListener('load', function (event) {
      GraphQLPlayground.init(document.getElementById('root'), {
        endpoint: %s,
        settings: {
          'request.credentials': 'include',
        }
      })
    })
  </script>
</body>
</html>|} (Kirin.Json.for_script (`String endpoint))
  in
  Response.html html

(** {1 Middleware} *)

let middleware ?(path = "/graphql") ?(enable_introspection = true) ~context schema =
  let answer = handler ~enable_introspection ~context schema in
  fun next req ->
    if Request.path req <> path then next req
    else
      match Request.meth req with
      | `POST -> answer req
      | (`GET | `HEAD) when Option.is_some (Request.query "query" req) -> answer req
      | `GET | `HEAD ->
        if enable_introspection then playground_handler ~endpoint:path req
        else respond introspection_is_off
      | _ -> Response.empty `Method_not_allowed |> Response.set_header "allow" "GET, HEAD, POST"

(** {1 Subscription Support (via WebSocket/SSE)} *)

(** Subscription field constructor *)
let subscription_field = Schema.subscription_field

(** {1 Error Helpers} *)

(** GraphQL error type *)
type graphql_error = {
  message : string;
  locations : (int * int) list option;
  path : string list option;
}

(** Create a GraphQL error response *)
let error_response ?(status = `Bad_request) errors =
  let error_json = `List (List.map (fun err ->
    let fields = [("message", `String err.message)] in
    let fields = match err.locations with
      | Some locs ->
        let locs_json = `List (List.map (fun (line, col) ->
          `Assoc [("line", `Int line); ("column", `Int col)]
        ) locs) in
        ("locations", locs_json) :: fields
      | None -> fields
    in
    let fields = match err.path with
      | Some path -> ("path", `List (List.map (fun s -> `String s) path)) :: fields
      | None -> fields
    in
    `Assoc fields
  ) errors) in
  Response.json ~status (`Assoc [("errors", error_json)])

(** Create a simple error *)
let error message = { message; locations = None; path = None }

(** Create error with location *)
let error_with_location message ~line ~column =
  { message; locations = Some [(line, column)]; path = None }

(** Create error with path *)
let error_with_path message path =
  { message; locations = None; path = Some path }

(** {1 Batched Queries} *)

(** Maximum number of queries in a single batched request.
    Prevents resource exhaustion from unbounded batch payloads. *)
let max_batch_size = 10

let batched_handler ?(max_batch = max_batch_size) ?(enable_introspection = true) ~context schema
    req =
  let answer = answer ~enable_introspection ~context schema req in
  match json_of req with
  | Error refusal -> respond refusal
  | Ok (`List requests) ->
    let count = List.length requests in
    if count > max_batch then
      respond (refuse (Printf.sprintf "Batch size %d exceeds maximum of %d" count max_batch))
    else Response.json (`List (List.map (fun json -> basic_to_safe (snd (answer json))) requests))
  | Ok json -> respond (answer json)
