(** A list of tasks, with routes that say what they read and what they answer. The OpenAPI
    document is made from the same declarations.

    {v
    dune exec examples/api/main.exe
    curl -H 'Content-Type: application/json' -d '{"text":"Water the plants"}' localhost:9003/tasks
    curl -X PATCH -H 'Content-Type: application/json' -d '{"done":true}' localhost:9003/tasks/1
    curl 'localhost:9003/tasks?done=true'
    curl -X DELETE localhost:9003/tasks/1
    curl localhost:9003/tasks/one
    curl localhost:9003/openapi.json
    v}

    http://localhost:9003 shows the document to people, and lets them try the routes. *)

module Api = Kirin.Api
module Schema = Kirin.Schema

type task = { id : int; text : string; is_done : bool }

let text = Schema.string ~min_length:1 ~max_length:200 ()

(* It has a name, so the document has it once, and calls it that. *)
let task =
  Schema.(
    named "Task"
      (obj
         (let+ id = field "id" (int ~minimum:1 ())
          and+ text = field "text" text
          and+ is_done = field "done" bool in
          { id; text; is_done })))

let to_json { id; text; is_done } =
  `Assoc [ ("id", `Int id); ("text", `String text); ("done", `Bool is_done) ]

(* {1 The tasks, in memory} *)

module Ids = Map.Make (Int)

type tasks = { next_id : int; by_id : task Ids.t }

let tasks = Atomic.make { next_id = 1; by_id = Ids.empty }
let find id = Ids.find_opt id (Atomic.get tasks).by_id

(* [fn tasks] is what the tasks are afterwards, and a result. It runs again when another
   request was faster. *)
let rec change fn =
  let before = Atomic.get tasks in
  let after, result = fn before in
  if Atomic.compare_and_set tasks before after then result else change fn

(* {1 The routes} *)

let id = Api.path Schema.(field "id" (int ~minimum:1 ()))
let not_there = Api.problem ~description:"There is no such task." `Not_found

let show_or_not_found = function
  | Some task -> Kirin.json (to_json task)
  | None -> Kirin.not_found ()

let list_tasks =
  Api.get "/tasks" ~summary:"Lists the tasks"
    (Api.query
       Schema.(optional_field "done" ~description:"Only those that are done, or only the others." bool))
    ~answers:[ Api.answer `OK (Schema.list task) ]
    (fun wanted _req ->
      let is_wanted task = Option.fold wanted ~none:true ~some:(Bool.equal task.is_done) in
      let found = List.filter is_wanted (List.map snd (Ids.bindings (Atomic.get tasks).by_id)) in
      Kirin.json (`List (List.map to_json found)))

let add_task =
  Api.post "/tasks" ~summary:"Adds a task"
    (Api.json Schema.(obj (field "text" text)))
    ~answers:[ Api.answer `Created task ]
    (fun text _req ->
      let task =
        change (fun { next_id; by_id } ->
          let task = { id = next_id; text; is_done = false } in
          ({ next_id = next_id + 1; by_id = Ids.add next_id task by_id }, task))
      in
      Kirin.json ~status:`Created (to_json task)
      |> Kirin.set_header "location" (Printf.sprintf "/tasks/%d" task.id))

let show_task =
  Api.get "/tasks/:id" ~summary:"Shows a task" id
    ~answers:[ Api.answer `OK task; not_there ]
    (fun id _req -> show_or_not_found (find id))

let change_task =
  Api.patch "/tasks/:id" ~summary:"Changes a task"
    ~description:"What is not sent stays as it is."
    Api.(
      let+ id = id
      and+ text, is_done =
        json
          Schema.(
            obj
              (let+ text = optional_field "text" text
               and+ is_done = optional_field "done" bool in
               (text, is_done)))
      in
      (id, text, is_done))
    ~answers:[ Api.answer `OK task; not_there ]
    (fun (id, text, is_done) _req ->
      show_or_not_found
        (change (fun tasks ->
           match Ids.find_opt id tasks.by_id with
           | None -> (tasks, None)
           | Some task ->
             let text = Option.value text ~default:task.text
             and is_done = Option.value is_done ~default:task.is_done in
             let task = { task with text; is_done } in
             ({ tasks with by_id = Ids.add id task tasks.by_id }, Some task))))

let remove_task =
  Api.delete "/tasks/:id" ~summary:"Removes a task" id
    ~answers:[ Api.empty `No_content; not_there ]
    (fun id _req ->
      let was_there =
        change (fun tasks -> ({ tasks with by_id = Ids.remove id tasks.by_id }, Ids.mem id tasks.by_id))
      in
      if was_there then Kirin.empty `No_content else Kirin.not_found ())

let routes = [ list_tasks; add_task; show_task; change_task; remove_task ]

(* {1 A page for people}

   It is Swagger UI, from a CDN. The browser takes only files with these hashes, and lets
   them do only what the policy says. *)

let viewer = "https://unpkg.com/swagger-ui-dist@5.36.0"
let start_viewer = {|SwaggerUIBundle({ url: "/openapi.json", dom_id: "#api" })|}

let page =
  Printf.sprintf
    {|<!doctype html>
<html lang="en">
<meta charset="utf-8">
<meta name="viewport" content="width=device-width">
<title>Tasks</title>
<link rel="stylesheet" href="%s/swagger-ui.css" crossorigin
  integrity="sha384-z/AtSaOHGn5MJ5auAHXUypohywlIWLBZo1jeGmhdpVIbCnFhxAH92cwdV41oyINc">
<div id="api"></div>
<script src="%s/swagger-ui-bundle.js" crossorigin
  integrity="sha384-fUpRgC19yPykTqzdrUbdAg8NTiu16NEKf9U12J+IJWCg8/1mEI8f2+PEIz60Wyd+"></script>
<script>%s</script>|}
    viewer viewer start_viewer

let policy =
  String.concat "; "
    [
      "default-src 'none'";
      Printf.sprintf "script-src %s/ %s" viewer (Kirin.Security_headers.script_hash start_viewer);
      Printf.sprintf "style-src %s/" viewer;
      "img-src 'self' data:";
      "connect-src 'self'";
      "frame-ancestors 'none'";
    ]

let show_api _req = Kirin.html page |> Kirin.set_header "content-security-policy" policy

let () =
  Kirin.start ~port:9003
  @@ Kirin.router
       (Kirin.get "/" show_api
        :: Kirin.get "/openapi.json" (Api.document ~title:"Tasks" ~version:"1" routes)
        :: routes)
