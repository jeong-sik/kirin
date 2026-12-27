(* The third door: tools, for language models. *)

open Kirin_auth
module Mcp = Kirin_mcp
module Schema = Kirin.Schema

let server store =
  let answer result = Result.map_error Store.what_to_say result in
  let task_of task = `Assoc [ ("task", Task.to_json task) ] in
  let list =
    Mcp.structured_tool "list_tasks" ~description:"Lists the tasks. The open ones come first."
      ~read_only:true
      ~output:Schema.(field "tasks" (list Task.schema))
      Schema.(return ())
      (fun _call () ->
        let all_of tasks = `Assoc [ ("tasks", `List (List.map Task.to_json tasks)) ] in
        answer (Result.map all_of (Store.all store)))
  in
  let add =
    Mcp.structured_tool "add_task" ~description:"Adds a task to the board" ~destructive:false
      ~output:Schema.(field "task" Task.schema)
      Task.text
      (fun call text ->
        answer (Result.map task_of (Store.add store ~by:(Mcp.principal call) text)))
  in
  let finish =
    Mcp.structured_tool "finish_task" ~description:"Says that a task is done" ~destructive:false
      ~idempotent:true
      ~output:Schema.(field "task" Task.schema)
      Task.id
      (fun _call id ->
        match answer (Store.finish store id) with
        | Ok (Some task) -> Ok (task_of task)
        | Ok None -> Error (Printf.sprintf "There is no task %d. See list_tasks." id)
        | Error _ as error -> error)
  in
  Mcp.server ~name:"board" ~version:"1.0.0"
    ~instructions:"The tasks of a team. People see at once what you change." [ list; add; finish ]

let routes program store =
  let denied : Auth.refusal -> Mcp.denial = function
    | Unknown -> Unauthenticated
    | Forbidden -> Answer (Kirin.problem `Forbidden)
    | Answer response -> Answer response
  in
  let access =
    Mcp.access ~id:Fun.id (fun req -> Result.map_error denied (Auth.run program req))
  in
  Mcp.routes (server store) ~access
