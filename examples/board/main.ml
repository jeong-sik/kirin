(** The tasks of a team, for people, for programs and for language models.

    {v
    dune exec examples/board/main.exe
    v}

    Open http://localhost:8000, twice, to see that a page hears of what the other one does.
    Then make a token on the page, for the other two:

    {v
    curl -H "Authorization: Bearer $TOKEN" localhost:8000/api/tasks
    curl -H "Authorization: Bearer $TOKEN" --json '{"text":"Water the plants"}' localhost:8000/api/tasks
    curl localhost:8000/api/openapi.json

    claude mcp add --transport http board http://localhost:8000/mcp \
      --header "Authorization: Bearer $TOKEN"
    v}

    [store.ml] has the tasks, and [web.ml], [json_api.ml] and [tools.ml] have a door each.
    [task.ml] says once, for all of them, what a task is. *)

type settings = { port : int; database : string }

let settings () =
  Kirin.Settings.from_environment
    Kirin.Schema.(
      let+ port = field "PORT" ~default:8000 (int ~minimum:0 ~maximum:65535 ())
      and+ database = field "DATABASE" ~default:"sqlite3:board.sqlite" (string ~min_length:1 ()) in
      { port; database })

let () =
  let { port; database } = settings () in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  match Kirin_db.connect ~sw ~env database with
  | Ok db -> Kirin.run ~sw ~env ~port (Kirin.router (Board.routes db))
  | Error error -> failwith (Kirin_db.error_to_string error)
