module Db = Kirin_db

type t = {
  db : Db.t;
  changes : unit Kirin.Hub.t;  (* that something has changed, and not what *)
}

(* {1 SQL} *)

let migrations =
  Db.Migrate.
    [
      migration ~version:1 ~name:"create_tasks"
        ~up:
          "CREATE TABLE tasks (id INTEGER PRIMARY KEY, text TEXT NOT NULL,
             is_done BOOLEAN NOT NULL, added_by TEXT NOT NULL);
           CREATE TABLE tokens (hash TEXT PRIMARY KEY, name TEXT NOT NULL)"
        ~down:"DROP TABLE tokens; DROP TABLE tasks";
      Db.Session_store.migration ~version:2;
    ]

let task =
  Db.Type.(
    product (fun id text is_done added_by -> { Task.id; text; is_done; added_by })
    @@ proj int (fun (task : Task.t) -> task.id)
    @@ proj string (fun (task : Task.t) -> task.text)
    @@ proj bool (fun (task : Task.t) -> task.is_done)
    @@ proj string (fun (task : Task.t) -> task.added_by)
    @@ proj_end)

let all_tasks =
  Db.(collect_req Type.unit task)
    "SELECT id, text, is_done, added_by FROM tasks ORDER BY is_done, id"

let add_task =
  Db.(find_req Type.(t2 string string) task)
    "INSERT INTO tasks (text, is_done, added_by) VALUES (?, FALSE, ?)
     RETURNING id, text, is_done, added_by"

let finish_task =
  Db.(find_opt_req Type.int task)
    "UPDATE tasks SET is_done = TRUE WHERE id = ? RETURNING id, text, is_done, added_by"

let add_token =
  Db.Infix.(Db.Type.(t2 string string ->. unit)) "INSERT INTO tokens (hash, name) VALUES (?, ?)"

let owner = Db.(find_opt_req Type.string Type.string) "SELECT name FROM tokens WHERE hash = ?"

(* {1 Tasks} *)

let create db =
  match Db.Migrate.up db migrations with
  | Ok _ -> { db; changes = Kirin.Hub.create () }
  | Error failure -> failwith (Db.Migrate.failure_to_string failure)

let changes t = t.changes
let all { db; _ } = Db.use db (fun (module C) -> C.collect_list all_tasks ())

(* First the change and then the news, because whoever hears of it reads the tasks again. *)
let tell { changes; _ } task = Kirin.Hub.publish changes (); task

let add t ~by text =
  Db.use t.db (fun (module C) -> C.find add_task (text, by)) |> Result.map (tell t)

let finish t id =
  Db.use t.db (fun (module C) -> C.find_opt finish_task id) |> Result.map (Option.map (tell t))

(* {1 Tokens}

   Only their hashes are in the database. So a copy of it lets nobody in. *)

let hash token = Digest.BLAKE256.(to_hex (string token))

let new_token { db; _ } name =
  let token = Kirin.Secure_random.random_base64url 32 in
  Db.use db (fun (module C) -> C.exec add_token (hash token, name)) |> Result.map (fun () -> token)

let owner_of_token { db; _ } token = Db.use db (fun (module C) -> C.find_opt owner (hash token))

(* {1 When the database does not answer} *)

(* The reason is for the log. Whoever has asked gets a sentence without it. *)
let what_to_say error =
  Kirin.Logger.error "%s" (Db.error_to_string error);
  Db.public_message error

let unavailable error = Kirin.problem `Service_unavailable ~detail:(what_to_say error)
