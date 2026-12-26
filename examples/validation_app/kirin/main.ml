(** One declaration of what a request may contain, for JSON, a form and a query
    string.

    {v
    curl -H 'Content-Type: application/json' -d '{"name":"Mina","age":7}' localhost:9001/api/users
    curl -d 'name=Mina&age=&role=teacher' localhost:9001/users
    curl 'localhost:9001/users?page=2'
    curl 'localhost:9001/users?page=0&size=x'
    v} *)

type role = Parent | Teacher

type user = {
  name : string;
  age : int option;
  role : role;
}

let roles = [ ("parent", Parent); ("teacher", Teacher) ]

let user =
  Kirin.Schema.(
    let+ name = field "name" (string ~min_length:2 ~max_length:20 ())
    and+ age = optional_field "age" (int ~minimum:0 ~maximum:150 ())
    and+ role = field ~default:Parent "role" (enum roles) in
    { name; age; role })

type page = { page : int; size : int }

let page =
  Kirin.Schema.(
    let+ page = field ~default:1 "page" (int ~minimum:1 ())
    and+ size = field ~default:20 "size" (int ~minimum:1 ~maximum:100 ()) in
    { page; size })

let describe user =
  let age = match user.age with Some age -> string_of_int age | None -> "unknown" in
  let role = match user.role with Parent -> "parent" | Teacher -> "teacher" in
  Printf.sprintf "%s, %s, age %s" user.name role age

(* A body that does not fit is answered with 400 and all of its errors. *)
let create_from_json =
  Kirin.validated (Kirin.Schema.obj user) (fun user _req ->
    Kirin.json (`Assoc [ ("created", `String (describe user)) ]))

(* A page for people shows the errors itself. *)
let create_from_form req =
  match Kirin.Input.form user req with
  | Ok user -> Kirin.html (Kirin.Template.html_escape (describe user))
  | Error (Invalid errors) ->
    let line (error : Kirin.Schema.Error.t) =
      Printf.sprintf "<li>%s %s</li>"
        (Kirin.Template.html_escape (String.concat "." error.path))
        (Kirin.Template.html_escape (Kirin.Schema.Error.message error))
    in
    Kirin.html ~status:`Bad_request ("<ul>" ^ String.concat "" (List.map line errors) ^ "</ul>")
  | Error error -> Kirin.Input.response error

let list_users =
  Kirin.validated_query page (fun { page; size } _req ->
    Kirin.text (Printf.sprintf "page %d with %d users" page size))

let routes = Kirin.router [
  Kirin.get "/users" list_users;
  Kirin.post "/users" create_from_form;
  Kirin.post "/api/users" create_from_json;
  Kirin.get "/api/users/schema" (fun _ -> Kirin.json (Kirin.Schema.json_schema (Kirin.Schema.obj user)));
]

let () = Kirin.start ~port:9001
  @@ routes
