(* The samples of docs/API.md and of kirin_graphql.mli: they compile, and their answers are
   the ones that the texts promise. What a sample leaves to the application stands before
   it. Those about types are in [test_graphql_docs_types]. *)

open Graphql_support
module E = Graphql_events

(* -- "A Schema", "Errors", "Limits", "Without HTTP" ---------------------------------------- *)

module Users_sample = struct
  open Kirin_graphql

  type user = { id : string; name : string }

  module Users = struct
    let all pool = !pool
    let find pool id = List.find_opt (fun user -> user.id = id) !pool

    let rename pool id name =
      let rename user = if user.id = id then { user with name } else user in
      pool := List.map rename !pool;
      find pool id
  end

  let pool = ref [ { id = "1"; name = "Ann" }; { id = "2"; name = "Bob" } ]
  let home _ = Kirin.html "home"

  let user =
    obj "User"
      ~fields:
        [ field "id" ~typ:(non_null id) ~args:Arg.[] ~resolve:(fun _ user -> user.id);
          field "name" ~typ:(non_null string) ~args:Arg.[] ~resolve:(fun _ user -> user.name) ]

  let query =
    [ field "user" ~typ:user
        ~args:Arg.[ arg "id" ~typ:(non_null id) ]
        ~resolve:(fun info () id -> Users.find info.ctx id) ]

  let mutations =
    [ io_field "rename" ~typ:(non_null user)
        ~args:Arg.[ arg "id" ~typ:(non_null id); arg "name" ~typ:(non_null string) ]
        ~resolve:(fun info () id name ->
          match Users.rename info.ctx id name with
          | Some user -> Ok user
          | None -> Error (error ~code:"NOT_FOUND" "There is no such user")) ]

  let app pool =
    Kirin.router
      (Kirin.get "/" home
       :: routes "/graphql" (schema query ~mutations) ~context:(fun _ -> pool))

  let schema = schema query ~mutations

  let _start pool =
    Kirin.start (Kirin.router (routes "/graphql" schema ~context:(fun _ -> pool)))

  let answer = execute schema ~ctx:pool {|{ user(id: "1") { name } }|}
  let limits = { default_limits with nesting = 20; batch = 10 }
  let api = routes "/graphql" schema ~limits ~context:(fun _ -> pool)
end

let get app target = Kirin.Response.body_to_string (app (Kirin.Request.make `GET target))

let post app body =
  Kirin.Response.body_to_string
    (app
       (Kirin.Request.make `POST "/graphql" ~body
          ~headers:[ ("Content-Type", "application/json") ]))

let users () =
  let open Users_sample in
  let expected = `Assoc [ ("data", `Assoc [ ("user", `Assoc [ ("name", `String "Ann") ]) ]) ] in
  Alcotest.(check string) "without HTTP" (to_text expected) (to_text answer);
  let app = app pool in
  Alcotest.(check string) "another route" "home" (get app "/");
  Alcotest.(check string) "by GET" (to_text expected)
    (get app ("/graphql?query=" ^ encode {|{ user(id: "1") { name } }|}));
  Alcotest.(check string) "by POST" (to_text expected)
    (post app
       {|{"query": "query ($id: ID!) { user(id: $id) { name } }", "variables": {"id": "1"}}|});
  let answer = Kirin_graphql.execute schema ~ctx:pool in
  check_json "an error"
    {|{"errors": [{"message": "There is no such user", "path": ["rename"],
                   "extensions": {"code": "NOT_FOUND"}}],
       "data": null}|}
    (answer {|mutation { rename(id: "3", name: "Eve") { name } }|});
  check_json "no error" (data {|{"rename": {"name": "Eve"}}|})
    (answer {|mutation { rename(id: "2", name: "Eve") { name } }|});
  let several = {|[{"query": "{ __typename }"}, {"query": "{ __typename }"}]|} in
  let one = data {|{"__typename": "Query"}|} in
  Alcotest.(check string) "an array"
    (compact (Printf.sprintf "[%s, %s]" one one))
    (post (Kirin.router api) several)

(* -- "Relay" ------------------------------------------------------------------------------- *)

module Relay_sample = struct
  open Kirin_graphql
  open Users_sample

  let node, node_field = Relay.node_definitions ()
  let user_as_node = add_type node user

  let find_node info global_id =
    match Relay.from_global_id global_id with
    | Some ("User", id) -> Option.map user_as_node (Users.find info.ctx id)
    | Some _ | None -> None

  let user_connection, _ = Relay.connection_definitions "User" user

  let query =
    [ node_field find_node;
      io_field "users" ~typ:(non_null user_connection)
        ~args:(Relay.args ())
        ~resolve:(fun info () first after last before ->
          Relay.(
            connection_from_list (Users.all info.ctx) (get_args first after last before)
            |> Result.map_error to_error)) ]

  let schema = Kirin_graphql.schema query
end

let relay () =
  let pool = ref Users_sample.[ { id = "7"; name = "Ann" } ] in
  let answer = Kirin_graphql.execute Relay_sample.schema ~ctx:pool in
  check_json "a page"
    (data
       {|{"users": {"edges": [{"node": {"name": "Ann"}}], "pageInfo": {"hasNextPage": false}}}|})
    (answer "{ users(first: 5) { edges { node { name } } pageInfo { hasNextPage } } }");
  let global_id = Kirin_graphql.Relay.to_global_id "User" "7" in
  check_json "an object by its id"
    (data {|{"node": {"__typename": "User", "name": "Ann"}}|})
    (answer
       (Printf.sprintf {|{ node(id: "%s") { __typename ... on User { name } } }|} global_id))

(* -- docs/MIGRATION-FROM-DREAM.md ---------------------------------------------------------- *)

module Hello_sample = struct
  let schema =
    Kirin_graphql.(schema [
      field "hello" ~typ:(non_null string) ~args:Arg.[]
        ~resolve:(fun _ () -> "world") ])

  let app = Kirin.router (Kirin_graphql.routes "/graphql" schema ~context:Fun.id)
end

let hello () =
  Alcotest.(check string) "hello"
    (compact (data {|{"hello": "world"}|}))
    (get Hello_sample.app "/graphql?query=%7Bhello%7D")

(* -- a schema for each request: "HTTP" ----------------------------------------------------- *)

module By_request = struct
  open Kirin_graphql

  let me name = field name ~typ:string ~args:Arg.[] ~resolve:(fun info () -> info.ctx)
  let for_everybody = schema [ me "me" ]
  let for_admins = schema [ me "me"; me "admin" ]
  let user_of req = Kirin.header "X-User" req
  let is_admin req = user_of req = Some "root"

  let graphql req =
    handler (if is_admin req then for_admins else for_everybody) ~context:user_of req
end

let by_request () =
  let check user expected =
    let headers = [ ("X-User", user) ] in
    let response =
      By_request.graphql (Kirin.Request.make `GET "/graphql?query=%7Badmin%7D" ~headers)
    in
    Alcotest.(check string) user (compact expected) (Kirin.Response.body_to_string response)
  in
  check "root" (data {|{"admin": "root"}|});
  check "ann" (invalid "Query has no field admin")

(* -- "Subscriptions" ----------------------------------------------------------------------- *)

module Chat_sample = struct
  open Kirin_graphql

  type message = { room : string; text : string }

  let message =
    obj "Message"
      ~fields:
        [ field "text" ~typ:(non_null string) ~args:Arg.[] ~resolve:(fun _ said -> said.text) ]

  let query = [ field "rooms" ~typ:int ~args:Arg.[] ~resolve:(fun _ () -> Some 2) ]

  let hub : message Kirin.Hub.t = Kirin.Hub.create ()

  let say =
    field "say" ~typ:(non_null message)
      ~args:Arg.[ arg "room" ~typ:(non_null id); arg "text" ~typ:(non_null string) ]
      ~resolve:(fun _ () room text ->
        let message = { room; text } in
        Kirin.Hub.publish hub message;
        message)

  let message_added =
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

  let schema = schema query ~mutations:[ say ] ~subscriptions:[ message_added ]
  let app = Kirin.router (routes "/graphql" schema ~context:ignore)
end

let chat () =
  Test_served.with_server (fun ~sleep:_ -> Chat_sample.app) @@ fun server ->
  let listen room =
    E.subscribe server
      (Printf.sprintf {|subscription { messageAdded(room: "%s") { text } }|} room)
  in
  let hello = E.next (data {|{"messageAdded": {"text": "Hello"}}|}) in
  let first = listen "1" in
  let second = listen "2" in
  check_answer Chat_sample.schema "somebody says something"
    {|mutation { say(room: "1", text: "Hello") { text } }|}
    (data {|{"say": {"text": "Hello"}}|});
  server.sleep 0.1;
  E.check "in this room" [ hello ] first;
  E.check "and not in the other" [] second;
  for _ = 1 to 1_001 do
    Kirin.Hub.publish Chat_sample.hub { Chat_sample.room = "3"; text = "a lot" }
  done;
  server.sleep 0.1;
  let missed =
    error "Load the room again" ~path:{|["messageAdded"]|} ~code:"MISSED_MESSAGES"
    |> Printf.sprintf {|{"errors": [%s]}|}
  in
  E.check "too much at once" [ hello; E.next missed; E.complete ] first;
  let last = listen "1" in
  Kirin.Hub.close Chat_sample.hub;
  server.sleep 0.1;
  E.check "there will be no more" [ E.complete ] last;
  E.check_ended "and that is all" last

let () =
  Alcotest.run "GraphQL, samples of the documentation"
    [ ( "samples",
        [ case "users" users;
          case "Relay" relay;
          case "after Dream" hello;
          case "a schema for each request" by_request;
          case "a chat" chat ] ) ]
