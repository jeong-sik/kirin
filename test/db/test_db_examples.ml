(** The examples of db.mli, migrate.mli, kirin_postgresql.mli, API.md and
    BREAKING-CHANGES.md, as they are there, and what they do. *)

open Alcotest
open Db_support

(* {1 db.mli} *)

let user_name =
  Kirin_db.find_opt_req Kirin_db.Type.int Kirin_db.Type.string
    "SELECT name FROM users WHERE id = ?"

let unavailable error =
  Kirin.Logger.error "%s" (Kirin_db.error_to_string error);
  Kirin.problem `Service_unavailable ~detail:(Kirin_db.public_message error)

let show_user db id =
  match Kirin_db.use db (fun (module C) -> C.find_opt user_name id) with
  | Ok (Some name) -> Kirin.text name
  | Ok None -> Kirin.not_found ()
  | Error error -> unavailable error

let insert_user =
  Kirin_db.Infix.(Kirin_db.Type.(string ->. unit)) "INSERT INTO users (name) VALUES (?)"

let register db name =
  match Kirin_db.use db (fun (module C) -> C.exec insert_user name) with
  | Ok () -> Kirin.text "Welcome"
  | Error ((`Request_failed _ | `Response_failed _) as error)
    when Caqti_error.cause error = `Unique_violation ->
    Kirin.problem `Conflict ~detail:"This name is taken"
  | Error error -> unavailable error

let address password =
  let uri = Uri.of_string "postgresql://app@db.internal/shop" in
  Uri.to_string (Uri.with_password uri (Some password))

(* Takes the amount only if it is there. *)
let withdraw =
  Kirin_db.(find_opt_req Type.(t3 int int int) Type.int)
    "UPDATE accounts SET balance = balance - ? WHERE id = ? AND balance >= ? RETURNING id"

let deposit =
  Kirin_db.Infix.(Kirin_db.Type.(t2 int int ->. unit))
    "UPDATE accounts SET balance = balance + ? WHERE id = ?"

let transfer db ~from ~into amount =
  Kirin_db.transaction db (fun (module C) ->
    match C.find_opt withdraw (amount, from, amount) with
    | Error error -> Error error
    | Ok None -> Error `Not_enough_money
    | Ok (Some _) -> C.exec deposit (amount, into))

let pay db ~from ~into amount =
  match transfer db ~from ~into amount with
  | Ok () -> Kirin.text "Paid"
  | Error `Not_enough_money ->
    Kirin.problem `Conflict ~detail:"Not enough money"
  | Error (#Kirin_db.error as error) -> unavailable error

let connection : Kirin_db.connection Hmap.key = Hmap.Key.create ()

let in_transaction db handler req =
  let respond c =
    let ctx = Hmap.add connection c (Kirin.Request.ctx req) in
    let response = handler (Kirin.Request.with_ctx ctx req) in
    if Kirin.Response.status_code response < 400 then Ok response
    else Error (`Refused response)
  in
  match Kirin_db.transaction db respond with
  | Ok response | Error (`Refused response) -> response
  | Error (#Kirin_db.error as error) -> unavailable error

let sign_up req =
  let (module C : Kirin_db.CONNECTION) = Hmap.get connection (Kirin.Request.ctx req) in
  match C.exec insert_user (Kirin.param "name" req) with
  | Ok () -> Kirin.text "Welcome"
  | Error error -> unavailable error

(* {1 migrate.mli} *)

let migrations =
  Kirin_db.Migrate.[
    migration ~version:1 ~name:"create_users"
      ~up:"CREATE TABLE users (id INTEGER PRIMARY KEY, name TEXT NOT NULL);
           CREATE INDEX users_by_name ON users (name);"
      ~down:"DROP TABLE users";
    migration ~version:2 ~name:"add_email"
      ~up:"ALTER TABLE users ADD COLUMN email TEXT"
      ~down:"ALTER TABLE users DROP COLUMN email";
  ]

let migrate db =
  match Kirin_db.Migrate.up db migrations with
  | Ok versions -> Kirin.Logger.info "%d migrations applied" (List.length versions)
  | Error { error = Newer_version version; _ } ->
    Kirin.Logger.warn "The database is at version %d already" version
  | Error failure -> failwith (Kirin_db.Migrate.failure_to_string failure)

let set_foreign_keys db value =
  match
    Kirin_db.use db (fun (module C) ->
      C.exec (Kirin_db.exec_req ("PRAGMA foreign_keys = " ^ value)) ())
  with
  | Ok () -> ()
  | Error error -> failwith (Kirin_db.error_to_string error)

let index_email =
  Kirin_db.Migrate.(
    without_transaction
      (migration ~version:3 ~name:"index_email"
         ~up:"DROP INDEX CONCURRENTLY IF EXISTS users_by_email;
              CREATE INDEX CONCURRENTLY users_by_email ON users (email)"
         ~down:"DROP INDEX CONCURRENTLY IF EXISTS users_by_email"))

(* {1 kirin_postgresql.mli} *)

let rec serializable ?(pause = 0.01) db f =
  match Kirin_db.transaction db ~isolation:Kirin_db.Serializable f with
  | Error error
    when pause < 1.
         && List.mem (Kirin_postgresql.sqlstate error) [ Some "40001"; Some "40P01" ] ->
    Eio_unix.sleep (Random.float pause);
    serializable ~pause:(2. *. pause) db f
  | result -> result

(* {1 BREAKING-CHANGES.md} *)

let notify =
  Kirin_db.find_req Kirin_db.Type.(t2 string string) Kirin_db.Type.int
    "SELECT 1 FROM pg_notify(?, ?)"

let tell db id =
  Kirin_db.use db (fun (module C) -> C.find notify ("orders", string_of_int id))

let rename_user =
  Kirin_db.Infix.(Kirin_db.Type.(t2 string int ->. unit)) "UPDATE users SET name = ? WHERE id = ?"

let log_change =
  Kirin_db.Infix.(Kirin_db.Type.(int ->. unit)) "INSERT INTO changes (user_id) VALUES (?)"

let rename db id name =
  Kirin_db.transaction db (fun (module C) ->
    match C.exec rename_user (name, id) with
    | Error error -> Error error
    | Ok () -> C.exec log_change id)

(* {1 What they do} *)

let with_uri_and_database f backend () =
  with_uri backend @@ fun uri ->
  in_event_loop @@ fun env _ ->
  Eio.Switch.run @@ fun sw ->
  let db =
    match Kirin_db.connect ~sw ~env uri with
    | Ok db -> db
    | Error error -> failwith (Kirin_db.error_to_string error)
  in
  f uri db

let with_database f backend = with_uri_and_database (fun _ db -> f backend db) backend

let execute db statements =
  let each (module C : Db.CONNECTION) done_before sql =
    let* () = done_before in
    C.exec (command sql) ()
  in
  ok (Db.use db (fun c -> List.fold_left (each c) (Ok ()) statements))

let ints db sql =
  ok (Db.use db (fun (module C) -> C.collect_list (Db.collect_req Db.Type.unit Db.Type.int sql) ()))

let answers message expected response =
  check (pair int string) message expected
    (Kirin.Response.status_code response, Kirin.Response.body_to_string response)

let test_requests =
  with_database @@ fun _ db ->
  execute db
    [ "CREATE TABLE users (id INTEGER, name TEXT UNIQUE)"; "INSERT INTO users VALUES (1, 'ann')" ];
  answers "a user" (200, "ann") (show_user db 1);
  check int "nobody" 404 (Kirin.Response.status_code (show_user db 2));
  answers "a new name" (200, "Welcome") (register db "bob");
  answers "the same again"
    (409, {|{"title":"Conflict","status":409,"detail":"This name is taken"}|})
    (register db "bob");
  execute db [ "DROP TABLE users" ];
  answers "an error"
    ( 503,
      {|{"title":"Service Unavailable","status":503,"detail":"The database could not process the request."}|} )
    (show_user db 1)

let test_transaction =
  with_database @@ fun _ db ->
  execute db
    [ "CREATE TABLE accounts (id INTEGER, balance INTEGER)";
      "INSERT INTO accounts VALUES (1, 100), (2, 0)" ];
  answers "enough" (200, "Paid") (pay db ~from:1 ~into:2 30);
  answers "not enough"
    (409, {|{"title":"Conflict","status":409,"detail":"Not enough money"}|})
    (pay db ~from:1 ~into:2 71);
  check (list int) "only the first was paid" [ 70; 30 ]
    (ints db "SELECT balance FROM accounts ORDER BY id")

(* A handler that fails after its first statement leaves nothing behind. *)
let test_transaction_around_a_handler =
  with_database @@ fun _ db ->
  execute db [ "CREATE TABLE users (id INTEGER, name TEXT)" ];
  let sign_up_and_then fail req =
    ignore (sign_up req : Kirin.Response.t);
    fail ()
  in
  let app =
    Kirin.router
      (Kirin.through [ in_transaction db ]
         [ Kirin.post "/users/:name" sign_up;
           Kirin.post "/users/:name/raise" (sign_up_and_then (fun () -> raise Exit));
           Kirin.post "/users/:name/conflict" (sign_up_and_then (fun () -> Kirin.problem `Conflict)) ])
  in
  let names what expected =
    check int what expected (List.hd (ints db "SELECT COUNT(*) FROM users"))
  in
  let status path =
    Kirin.Response.status_code (Kirin.Server.answer app (Kirin.Request.make `POST path))
  in
  check int "an exception" 500 (status "/users/ann/raise");
  names "is rolled back" 0;
  check int "an error" 409 (status "/users/ann/conflict");
  names "is rolled back too" 0;
  check int "a success" 200 (status "/users/ann");
  names "is there" 1

let test_rename =
  with_database @@ fun _ db ->
  execute db
    [ "CREATE TABLE users (id INTEGER, name TEXT)"; "INSERT INTO users VALUES (1, 'ann')";
      "CREATE TABLE changes (user_id INTEGER)" ];
  ok (rename db 1 "eve");
  answers "renamed" (200, "eve") (show_user db 1);
  check (list int) "logged" [ 1 ] (ints db "SELECT user_id FROM changes")

let test_address () =
  check string "a password with a character that has a meaning"
    "postgresql://app:s3%5Ecret@db.internal/shop" (address "s3^cret")

(* The second call is the one of an instance that starts later. The third one is
   the one of an old release, after a new one has changed the database. *)
let test_migrate =
  with_database @@ fun backend db ->
  migrate db;
  migrate db;
  let newer =
    if is_postgres backend then index_email
    else Kirin_db.Migrate.migration ~version:3 ~name:"more" ~up:"CREATE TABLE more (x int)" ~down:""
  in
  ignore (Kirin_db.Migrate.up db (migrations @ [ newer ]) : (int list, Kirin_db.Migrate.failure) result);
  migrate db;
  check (list int) "all three" [ 1; 2; 3 ]
    (ints db "SELECT version FROM _kirin_migrations ORDER BY version")

(* What SQLite's documentation recommends for changes that ALTER TABLE cannot
   make. With foreign keys on, DROP TABLE would delete the posts. *)
let test_replace_a_table =
  with_database @@ fun _ db ->
  let migrations =
    Kirin_db.Migrate.[
      migration ~version:1 ~name:"create"
        ~up:"CREATE TABLE users (id INTEGER PRIMARY KEY);
             CREATE TABLE posts (author INTEGER REFERENCES users ON DELETE CASCADE);
             INSERT INTO users VALUES (1); INSERT INTO posts VALUES (1)"
        ~down:"";
      migration ~version:2 ~name:"replace_users"
        ~up:"CREATE TABLE new_users (id INTEGER PRIMARY KEY, name TEXT NOT NULL DEFAULT '');
             INSERT INTO new_users (id) SELECT id FROM users;
             DROP TABLE users;
             ALTER TABLE new_users RENAME TO users"
        ~down:"";
    ]
  in
  let migrate db =
    match Kirin_db.Migrate.up db migrations with
    | Ok _ -> ()
    | Error failure -> fail (Kirin_db.Migrate.failure_to_string failure)
  in
  execute db [ "PRAGMA foreign_keys = ON" ];
  set_foreign_keys db "OFF";
  migrate db;
  set_foreign_keys db "ON";
  check (list int) "the post is still there" [ 1 ] (ints db "SELECT author FROM posts");
  check (list int) "foreign keys are on" [ 1 ] (ints db "PRAGMA foreign_keys")

(* Both transactions read before one of them writes. PostgreSQL lets the first
   one commit, and refuses the other. *)
let test_serializable =
  with_database @@ fun _ db ->
  execute db [ "CREATE TABLE tickets (number INTEGER)" ];
  let count = one_int "SELECT count(*) FROM tickets" in
  let insert = Db.Infix.(Db.Type.int ->. Db.Type.unit) "INSERT INTO tickets VALUES (?)" in
  let both_have_read, set_both_have_read = Eio.Promise.create () in
  let runs = ref 0 in
  let take_a_ticket () =
    ok
      (serializable db (fun (module C) ->
         let* number = C.find count () in
         incr runs;
         if !runs = 2 then Eio.Promise.resolve set_both_have_read ();
         Eio.Promise.await both_have_read;
         C.exec insert number))
  in
  Eio.Fiber.both take_a_ticket take_a_ticket;
  check (list int) "two tickets" [ 0; 1 ] (ints db "SELECT number FROM tickets ORDER BY number");
  (* PostgreSQL may refuse both of them the first time. *)
  check bool "a transaction ran again" true (!runs > 2)

let test_sqlstate =
  with_database @@ fun _ db ->
  let code sql =
    match Db.use db (fun (module C) -> C.exec (command sql) ()) with
    | Ok () -> failf "%s: Ok" sql
    | Error error -> Kirin_postgresql.sqlstate error
  in
  let is_code = check (option string) in
  execute db [ "CREATE TABLE a (x INTEGER UNIQUE)"; "INSERT INTO a VALUES (1)" ];
  is_code "a duplicate" (Some "23505") (code "INSERT INTO a VALUES (1)");
  is_code "no such table" (Some "42P01") (code "DROP TABLE nowhere");
  is_code "a statement that kirin does not send" None (code "BEGIN");
  is_code "an error of the pool" None (Kirin_postgresql.sqlstate `Pool_closed);
  let connection_lost =
    Caqti_driver_postgresql.Result_error_msg
      { error_message = "server closed the connection unexpectedly"; sqlstate = "" }
  in
  is_code "an error of libpq" None
    (Kirin_postgresql.sqlstate
       (Caqti_error.request_failed ~uri:Uri.empty ~query:"SELECT 1" connection_lost))

let test_notify =
  with_uri_and_database @@ fun uri db ->
  let listener = new Postgresql.connection ~conninfo:uri () in
  Fun.protect ~finally:(fun () -> listener#finish) @@ fun () ->
  ignore (listener#exec ~expect:[ Postgresql.Command_ok ] "LISTEN orders");
  check int "sent" 1 (ok (tell db 42));
  ignore (listener#exec ~expect:[ Postgresql.Tuples_ok ] "SELECT 1");
  match listener#notifies with
  | None -> fail "no notification arrived"
  | Some { Postgresql.Notification.name; extra; _ } ->
    check (pair string string) "notification" ("orders", "42") (name, extra)

let () =
  let on backend name test = test_case name `Quick (test backend) in
  let everywhere backend =
    [ on backend "requests" test_requests; on backend "a transaction" test_transaction;
      on backend "a transaction around a handler" test_transaction_around_a_handler;
      on backend "errors of statements" test_rename; on backend "migrate" test_migrate ]
  in
  run "Db examples"
    [
      ( "SQLite",
        everywhere Sqlite_file
        @ [ on Sqlite_file "replace a table" test_replace_a_table;
            test_case "an address" `Quick test_address ] );
      ( "PostgreSQL",
        everywhere Postgres
        @ [ on Postgres "serializable" test_serializable; on Postgres "sqlstate" test_sqlstate;
            on Postgres "notify" test_notify ] );
    ]
