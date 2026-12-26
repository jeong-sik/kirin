(** The code of API.md, "Again and Again", and what BREAKING-CHANGES.md has in place of
    [Sync], as it is there: work with a database, several processes that leave it to one
    of them, and changes that everybody hears of. *)

open Alcotest
open Db_support

(* {1 The application} *)

let insert_score = Db.Infix.(Db.Type.int ->. Db.Type.unit) "INSERT INTO scores VALUES (?)"
let ask_for_score () = 42
let insert_note = Db.Infix.(Db.Type.string ->. Db.Type.unit) "INSERT INTO notes VALUES (?)"
let apply_mutations note (module C : Kirin.Db.CONNECTION) = C.exec insert_note note

(* {1 API.md} *)

let old_sessions = Kirin.Db.exec_req "DELETE FROM sessions WHERE expires < now()"

let delete_old_sessions db () =
  Kirin.Db.use db (fun (module C) -> C.exec old_sessions ())
  |> Result.map_error Kirin.Db.error_to_string

let lock =
  Kirin.Db.(find_req Type.string Type.bool)
    "SELECT pg_try_advisory_xact_lock(hashtext(?))"

let begin_if_due =
  Kirin.Db.(find_opt_req Type.(t2 string float) Type.int)
    "INSERT INTO last_runs (name, began) VALUES (?, now())
     ON CONFLICT (name) DO UPDATE SET began = now()
     WHERE last_runs.began < now() - make_interval(secs => ?)
     RETURNING 1"

let in_one_process db name ~at_most_every work () =
  let ( let* ) = Result.bind in
  let work_if_due (module C : Kirin.Db.CONNECTION) =
    let* is_alone = C.find lock name in
    let* begun = if is_alone then C.find_opt begin_if_due (name, at_most_every) else Ok None in
    match begun with
    | None -> Ok ()
    | Some _ -> work (module C : Kirin.Db.CONNECTION)
  in
  Result.map_error Kirin.Db.error_to_string (Kirin.Db.transaction db work_if_due)

let read_scores (module C : Kirin.Db.CONNECTION) = C.exec insert_score (ask_for_score ())

let schedule db =
  [
    Kirin.Schedule.every 600. ~name:"read the scores" ~time_limit:60.
      (in_one_process db "read the scores" ~at_most_every:540. read_scores);
  ]

(* {1 BREAKING-CHANGES.md} *)

let changes : unit Kirin.Hub.t = Kirin.Hub.create ()

let push db req =
  match Kirin.Db.transaction db (apply_mutations (Kirin.body req)) with
  | Ok () ->
    Kirin.Hub.publish changes ();
    Kirin.empty `No_content
  | Error error -> Kirin.problem `Service_unavailable ~detail:(Kirin.Db.public_message error)

let poke req =
  let something_new = Kirin.Sse.event "poke" "" in
  Kirin.Sse.follow changes req
    ~snapshot:(fun () -> [ something_new ])
    ~event:(fun () -> Some something_new)

(* {1 What it does} *)

let execute db sql = ok (Db.use db (fun (module C) -> C.exec (command sql) ()))

(* Two processes that know nothing of each other but the database. *)
let with_two_processes backend test () =
  with_uri backend @@ fun uri ->
  in_event_loop @@ fun env _ ->
  Eio.Switch.run @@ fun sw ->
  let config = config_for backend Db.default_config in
  let connect () = ok (Db.connect ~sw ~env ~config uri) in
  let one = connect () and other = connect () in
  execute one "CREATE TABLE last_runs (name text PRIMARY KEY, began timestamptz NOT NULL)";
  execute one "CREATE TABLE runs (process text)";
  test one other

let add_run = Db.Infix.(Db.Type.string ->. Db.Type.unit) "INSERT INTO runs VALUES (?)"

let check_rows name db sql expected =
  check (list string) name expected (ok (Db.use db (fun (module C) -> C.collect_list (text_rows sql) ())))

let check_runs name db = check_rows name db "SELECT process FROM runs ORDER BY process"

let hour = 3600.

(* What a schedule calls in [process]. *)
let count ?(at_most_every = hour) ?(meanwhile = fun () -> Ok ()) db process =
  in_one_process db "count" ~at_most_every (fun (module C) ->
    let* () = C.exec add_run process in
    meanwhile ())

let is_done = check (result unit string) "no failure" (Ok ())

let one_does_it one other =
  ignore (schedule one : Kirin.Schedule.work list);
  is_done
    (count one "one"
       ~meanwhile:(fun () ->
         (* This would hang if it waited for the first one. *)
         is_done (count other "other" ());
         Ok ())
       ());
  is_done (count other "other" ());
  is_done (count one "one" ());
  check_runs "once" one [ "one" ];
  is_done (count other "other" ~at_most_every:0. ());
  check_runs "and later the other one" one [ "one"; "other" ]

let a_failure_is_not_a_run one other =
  let failed = count one "one" ~meanwhile:(fun () -> Error `Pool_timeout) () in
  check bool "it says so" true (Result.is_error failed);
  check_raises "an exception" Exit (fun () ->
    ignore (count one "one" ~meanwhile:(fun () -> raise Exit) () : (unit, string) result));
  check_runs "nothing is left of it" one [];
  is_done (count other "other" ());
  check_runs "the other one can do it at once" one [ "other" ]

let work_with_a_database one _ =
  execute one "CREATE TABLE sessions (name text, expires timestamptz NOT NULL)";
  execute one
    "INSERT INTO sessions VALUES
     ('old', now() - interval '1 hour'), ('new', now() + interval '1 hour')";
  is_done (delete_old_sessions one ());
  check_rows "the old ones are gone" one "SELECT name FROM sessions" [ "new" ];
  execute one "DROP TABLE sessions";
  match delete_old_sessions one () with
  | Ok () -> fail "there are no sessions"
  | Error reason -> check bool "the log has the reason" true (contains reason "sessions")

let changes_of_clients one _ =
  execute one "CREATE TABLE notes (note text)";
  let news = Kirin.Hub.subscribe changes in
  let push () =
    Kirin.Response.status_code (push one (Kirin.Request.make `POST "/" ~body:"milk"))
  in
  check int "stored" 204 (push ());
  check_rows "in the database" one "SELECT note FROM notes" [ "milk" ];
  check bool "everybody hears of it" true (Kirin.Hub.poll news = Some (Kirin.Hub.Message ()));
  execute one "DROP TABLE notes";
  check int "not stored" 503 (push ());
  check bool "nobody hears of it" true (Kirin.Hub.poll news = None);
  check (option string) "as events" (Some "text/event-stream")
    (Kirin.Response.header "content-type" (poke (Kirin.Request.make `GET "/")))

let () =
  let on backend =
    [
      test_case "work with a database" `Quick (with_two_processes backend work_with_a_database);
      test_case "one of two does it" `Quick (with_two_processes backend one_does_it);
      test_case "a failure is not a run" `Quick (with_two_processes backend a_failure_is_not_a_run);
      test_case "changes of clients" `Quick (with_two_processes backend changes_of_clients);
    ]
  in
  run "Schedule of several processes" [ ("PostgreSQL", on Postgres); ("PgBouncer", on Pgbouncer) ]
