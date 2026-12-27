(* The second door: JSON, for programs. *)

open Kirin_auth
module Api = Kirin.Api
module Schema = Kirin.Schema

let routes program store =
  let answer ?status = function
    | Ok json -> Kirin.json ?status json
    | Error error -> Store.unavailable error
  in
  let list =
    Api.get "/api/tasks" ~summary:"Lists the tasks" (Auth.input program)
      ~answers:[ Api.answer `OK (Schema.list Task.schema) ]
      (fun _name _req ->
        answer (Result.map (fun all -> `List (List.map Task.to_json all)) (Store.all store)))
  in
  let add =
    Api.post "/api/tasks" ~summary:"Adds a task"
      Api.(
        let+ name = Auth.input program
        and+ text = json (Schema.obj Task.text) in
        (name, text))
      ~answers:[ Api.answer `Created Task.schema ]
      (fun (name, text) _req ->
        answer ~status:`Created (Result.map Task.to_json (Store.add store ~by:name text)))
  in
  let finish =
    Api.post "/api/tasks/:id/done" ~summary:"Says that a task is done"
      Api.(
        let+ _name = Auth.input program
        and+ id = path Task.id in
        id)
      ~answers:[ Api.answer `OK Task.schema; Api.problem `Not_found ]
      (fun id _req ->
        match Store.finish store id with
        | Ok (Some task) -> Kirin.json (Task.to_json task)
        | Ok None -> Kirin.not_found ()
        | Error error -> Store.unavailable error)
  in
  let routes = [ list; add; finish ] in
  Kirin.get "/api/openapi.json" (Api.document ~title:"Board" ~version:"1" routes) :: routes
