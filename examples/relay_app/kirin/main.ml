(** The server for the Relay frontend next door.

    Run: dune exec examples/relay_app/kirin/main.exe
    It answers at http://localhost:9000/graphql. *)

open Kirin_graphql

type user = { id : string; name : string }

let users =
  List.mapi
    (fun i name -> { id = string_of_int (i + 1); name })
    [ "Alice"; "Bob"; "Charlie"; "David"; "Eve" ]

let find id = List.find_opt (fun user -> user.id = id) users

(* Relay keeps each object under its id. So no two of them can have the same one, also when
   they are of different types. *)
let user =
  obj "User"
    ~fields:
      [ field "id" ~typ:(non_null id) ~args:Arg.[]
          ~resolve:(fun _ user -> Relay.to_global_id "User" user.id);
        field "name" ~typ:(non_null string) ~args:Arg.[] ~resolve:(fun _ user -> user.name) ]

(* With such an id Relay asks for one object again. *)
let node, node_field = Relay.node_definitions ()
let user_as_node = add_type node user

let find_node _ global_id =
  match Relay.from_global_id global_id with
  | Some ("User", id) -> Option.map user_as_node (find id)
  | Some _ | None -> None

let user_connection, _ = Relay.connection_definitions "User" user

let schema =
  schema
    [ node_field find_node;
      io_field "users" ~typ:(non_null user_connection) ~args:(Relay.args ())
        ~resolve:(fun _ () first after last before ->
          Relay.connection_from_list users (Relay.get_args first after last before)
          |> Result.map_error Relay.to_error) ]

let () = Kirin.start ~port:9000 (Kirin.router (routes "/graphql" schema ~context:ignore))
