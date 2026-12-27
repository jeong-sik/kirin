(** Kirin_db on SQLite and PostgreSQL: statements, transactions and sessions. See
    {!Db_support} for the databases, and [test_db_connect.ml] for opening. *)

open Alcotest
open Db_support

exception Handler_bug

let insert = Db.Infix.(Db.Type.string ->. Db.Type.unit) "INSERT INTO items (name) VALUES (?)"
let all_items = text_rows "SELECT name FROM items ORDER BY name"
let add (module C : Db.CONNECTION) name = C.exec insert name

let stored db message expected =
  check (list string) message expected
    (ok (Db.use db (fun (module C) -> C.collect_list all_items ())))

(* Whatever a transaction does, its result has to tell the truth. *)
let stored_as_reported db result ~if_ok ~if_error =
  match result with
  | Ok () -> stored db "stored after Ok" if_ok
  | Error (#Db.error as error) ->
    ignore (Db.error_to_string error);
    stored db "stored after Error" if_error

let create_items db =
  ok
    (Db.use db (fun (module C) ->
       C.exec (command "CREATE TABLE items (name TEXT PRIMARY KEY)") ()))

(* A database with an empty table [items]. *)
let with_items ?(config = Db.default_config) ?(change_env = Fun.id) f backend () =
  with_uri backend @@ fun uri ->
  in_event_loop @@ fun full_env env ->
  Eio.Switch.run @@ fun sw ->
  let config = config_for backend config in
  let db = ok (Db.connect ~sw ~env:(change_env env) ~config uri) in
  create_items db;
  f full_env db

(* {1 On every database} *)

let test_rows =
  with_items @@ fun _ db ->
  ok (Db.use db (fun c -> let* () = add c "b" in add c "a"));
  stored db "both rows" [ "a"; "b" ]

let test_commit =
  with_items @@ fun _ db ->
  ok (Db.transaction db (fun c -> let* () = add c "a" in add c "b"));
  stored db "both rows" [ "a"; "b" ]

let test_error_of_the_app =
  with_items @@ fun _ db ->
  (match Db.transaction db (fun c -> let* () = add c "a" in Error `Out_of_stock) with
   | Error `Out_of_stock -> ()
   | Error (#Db.error as error) -> fail (Db.error_to_string error)
   | Ok () -> fail "the error is lost");
  stored db "nothing" []

let test_exception =
  with_items @@ fun _ db ->
  check_raises "it reaches the caller" Handler_bug (fun () ->
    ok (Db.transaction db (fun c -> let* () = add c "a" in raise Handler_bug)));
  stored db "nothing" [];
  ok (Db.transaction db (fun c -> add c "b"));
  stored db "the next transaction is stored" [ "b" ]

let slow backend =
  one_int
    (if is_postgres backend then "SELECT 1 FROM pg_sleep(0.3)"
     else
       "WITH RECURSIVE n(i) AS (SELECT 1 UNION ALL SELECT i + 1 FROM n WHERE i < 200000) \
        SELECT count(*) FROM n")

(* Run [f started] and cancel it when it waits for the first time after it called
   [started]: for the answer to a statement, however fast that is. *)
let cancel_after_start f =
  let started, set_started = Eio.Promise.create () in
  Eio.Fiber.first
    (fun () ->
      f (Eio.Promise.resolve set_started);
      Eio.Fiber.check ();
      fail "it was not cancelled")
    (fun () -> Eio.Promise.await started)

let test_cancelled_during_a_statement backend =
  with_items
    (fun _ db ->
      ok (Db.transaction db (fun c -> add c "before"));
      cancel_after_start (fun started ->
        ok
          (Db.transaction db (fun ((module C) as c) ->
             let* () = add c "cancelled" in
             started ();
             let* (_ : int) = C.find (slow backend) () in
             let* () = add c "too late" in
             fail "a statement was sent after the cancellation")));
      stored db "the transaction is rolled back" [ "before" ];
      ok (Db.transaction db (fun c -> add c "after"));
      stored db "the next transaction is stored" [ "after"; "before" ])
    backend

let test_cancelled_between_statements =
  with_items @@ fun _ db ->
  cancel_after_start (fun started ->
    ok
      (Db.transaction db (fun c ->
         let* () = add c "cancelled" in
         started ();
         Eio.Fiber.await_cancel ())));
  stored db "the transaction is rolled back" [];
  check int "nothing stays lent" 0 (Db.stats db).lent

let show_cause ppf cause = Format.pp_print_string ppf (Caqti_error.show_cause cause)

let test_cause_of_a_duplicate backend =
  with_items
    (fun _ db ->
      let cause sql =
        match Db.use db (fun (module C) -> C.exec (command sql) ()) with
        | Error ((`Request_failed _ | `Response_failed _) as error) -> Caqti_error.cause error
        | Error error -> fail (Db.error_to_string error)
        | Ok () -> failf "%s: stored twice" sql
      in
      let is_cause = check (testable show_cause ( = )) in
      ok
        (Db.use db (fun (module C) ->
           let* () =
             C.exec (command "CREATE TABLE users (id INTEGER PRIMARY KEY, name TEXT UNIQUE)") ()
           in
           C.exec (command "INSERT INTO users VALUES (1, 'ann')") ()));
      is_cause "a UNIQUE column" `Unique_violation (cause "INSERT INTO users VALUES (2, 'ann')");
      is_cause "a PRIMARY KEY"
        (if is_postgres backend then `Unique_violation
         else `Integrity_constraint_violation__don't_match)
        (cause "INSERT INTO users VALUES (1, 'bob')"))
    backend

let expect_violation = function
  | Ok () -> fail "reported as stored"
  | Error #Db.error -> ()

(* PostgreSQL answers COMMIT with success and rolls back. *)
let test_ignored_error_in_a_transaction =
  with_items @@ fun _ db ->
  ok (Db.use db (fun c -> add c "taken"));
  let result =
    Db.transaction db (fun c ->
      let* () = add c "new" in
      expect_violation (add c "taken");
      Ok ())
  in
  stored_as_reported db result ~if_ok:[ "new"; "taken" ] ~if_error:[ "taken" ]

(* A deferred constraint is checked by COMMIT. If it is violated, PostgreSQL ends
   the transaction and SQLite does not. *)
let test_commit_fails backend =
  with_items
    (fun _ db ->
      let run (module C : Db.CONNECTION) sql = C.exec (command sql) () in
      ok
        (Db.use db (fun c ->
           let* () = if is_postgres backend then Ok () else run c "PRAGMA foreign_keys = ON" in
           run c
             "CREATE TABLE notes (item TEXT REFERENCES items (name) DEFERRABLE INITIALLY DEFERRED)"));
      let violate c = run c "INSERT INTO notes VALUES ('missing')" in
      expect_violation (Db.transaction db (fun c -> let* () = add c "a" in violate c));
      stored db "nothing" [];
      ok
        (Db.use db (fun ((module C) as c) ->
           let* () = C.start () in
           let* () = add c "a" in
           let* () = violate c in
           expect_violation (C.commit ());
           ignore (add c "b" : (unit, Db.error) result);
           expect_violation (C.commit ());
           C.rollback ()));
      stored db "nothing after two attempts either" [];
      ok (Db.transaction db (fun c -> add c "c"));
      stored db "the next transaction is stored" [ "c" ])
    backend

let test_savepoint =
  with_items @@ fun _ db ->
  ok (Db.use db (fun c -> add c "taken"));
  ok
    (Db.transaction db (fun ((module C) as c) ->
       let* () = add c "new" in
       let* () = C.exec (command "SAVEPOINT attempt") () in
       expect_violation (add c "taken");
       C.exec (command "ROLLBACK TO SAVEPOINT attempt") ()));
  stored db "the transaction goes on after the savepoint" [ "new"; "taken" ]

(* {2 Requests that are not sent} *)

let error_of (module C : Db.CONNECTION) request =
  match C.exec request () with
  | Ok () -> fail "it was accepted"
  | Error error -> Db.error_to_string error

let refused message ~because c request =
  let text = error_of c request in
  check bool (Printf.sprintf "%s: %S" message text) true (contains text because)

(* If one of them were sent, the transaction would end, or PostgreSQL would
   refuse everything after it. *)
let test_transaction_control =
  with_items @@ fun _ db ->
  let send_all c =
    List.iter
      (fun sql -> refused sql ~because:"Kirin_db.transaction" c (command sql))
      [ "BEGIN"; "begin immediate"; "START TRANSACTION"; "COMMIT"; "END"; "ROLLBACK";
        "/* ; */ ROLLBACK"; "-- ;\nROLLBACK;" ]
  in
  ok (Db.use db (fun c -> send_all c; add c "outside"));
  ok (Db.transaction db (fun c -> let* () = add c "inside" in send_all c; Ok ()));
  (match Db.transaction db (fun c -> let* () = add c "undone" in send_all c; Error `Stop) with
   | Error `Stop -> ()
   | Ok () | Error #Db.error -> fail "the error is lost");
  stored db "as if they had not been there" [ "inside"; "outside" ]

(* SQLite would start a transaction. *)
let test_savepoint_without_a_transaction =
  with_items @@ fun _ db ->
  ok
    (Db.use db (fun c ->
       refused "SAVEPOINT" ~because:"needs a transaction" c (command "SAVEPOINT s");
       add c "a"));
  stored db "the connection goes on" [ "a" ]

let test_several_statements_in_a_request =
  with_items @@ fun _ db ->
  let two = "INSERT INTO items (name) VALUES ('a'); INSERT INTO items (name) VALUES ('b')" in
  let prepared = Db.Infix.(Db.Type.unit ->. Db.Type.unit) two in
  let oneshot = Db.Infix.(Db.Type.unit ->. Db.Type.unit) ~oneshot:true two in
  ok
    (Db.use db (fun ((module C) as c) ->
       refused "prepared" ~because:"one statement" c prepared;
       refused "oneshot" ~because:"one statement" c oneshot;
       let* () = C.exec (command "INSERT INTO items (name) VALUES ('c;d')") () in
       C.exec (command "INSERT INTO items (name) VALUES ('e');") ()));
  stored db "a semicolon alone is no second statement" [ "c;d"; "e" ]

(* {2 More transactions} *)

let test_exception_caught_in_a_transaction =
  with_items @@ fun _ db ->
  let result =
    Db.transaction db (fun ((module C) as c) ->
      let* () = add c "a" in
      (match C.fold all_items (fun _ () -> raise Handler_bug) () () with
       | Ok () | Error #Db.error -> fail "the exception is lost"
       | exception Handler_bug -> ());
      add c "b")
  in
  stored_as_reported db result ~if_ok:[ "a"; "b" ] ~if_error:[]

let test_transaction_left_open =
  with_items @@ fun _ db ->
  (match Db.use db (fun ((module C) as c) -> let* () = C.start () in add c "a") with
   | Ok () | Error #Db.error -> fail "a missing commit went unnoticed"
   | exception Invalid_argument _ -> ());
  stored db "rolled back after Ok" [];
  expect_violation
    (Db.use db (fun ((module C) as c) ->
       let* () = C.start () in
       let* () = add c "a" in
       let* () = add c "a" in
       C.commit ()));
  stored db "rolled back after Error" [];
  ok
    (Db.use db (fun ((module C) as c) ->
       let* () = C.start () in
       let* () = add c "a" in
       C.commit ()));
  stored db "a complete one is stored" [ "a" ]

let test_misused_transaction =
  with_items @@ fun _ db ->
  let refused name (f : Db.connection -> (unit, Db.error) result) =
    match Db.transaction db (fun c -> let* () = add c "a" in f c) with
    | Ok () | Error _ -> failf "%s was accepted" name
    | exception Invalid_argument _ -> stored db name []
  in
  refused "start" (fun (module C) -> C.start ());
  refused "commit" (fun (module C) -> C.commit ());
  refused "rollback" (fun (module C) -> C.rollback ());
  refused "with_transaction" (fun (module C) -> C.with_transaction (fun () -> Ok ()))

(* The function goes on with the connection after each of them. *)
let test_with_transaction =
  with_items @@ fun _ db ->
  ok
    (Db.use db (fun ((module C) as c) ->
       let* () = C.with_transaction (fun () -> add c "complete") in
       (match C.with_transaction (fun () -> let* () = add c "error" in Error `Stop) with
        | Error `Stop -> ()
        | Ok () | Error #Db.error -> fail "the error is lost");
       (match C.with_transaction (fun () -> let* () = add c "exception" in raise Handler_bug) with
        | Ok () | Error #Db.error -> fail "the exception is lost"
        | exception Handler_bug -> ());
       cancel_after_start (fun started ->
         ok
           (C.with_transaction (fun () ->
              let* () = add c "cancelled" in
              started ();
              Eio.Fiber.await_cancel ())));
       add c "last"));
  stored db "the others are rolled back" [ "complete"; "last" ]

let test_iter_s_may_use_the_connection =
  with_items @@ fun _ db ->
  ok (Db.use db (fun c -> let* () = add c "a" in add c "b"));
  ok
    (Db.use db (fun ((module C) as c) ->
       C.iter_s all_items (fun name -> Eio.Fiber.yield (); add c (name ^ "2")) ()));
  stored db "a statement for each row" [ "a"; "a2"; "b"; "b2" ]

let test_populate =
  with_items @@ fun _ db ->
  let copy rows (module C : Db.CONNECTION) =
    C.populate ~table:"items" ~columns:[ "name" ] Db.Type.string rows
  in
  (match Db.transaction db (copy (Caqti_eio.Stream.of_list [ "a"; "b" ])) with
   | Ok () -> ()
   | Error (`Congested nothing) -> (match (nothing : Caqti_error.counit) with _ -> .)
   | Error (#Db.error as error) -> fail (Db.error_to_string error));
  let broken () = Caqti_eio.Stream.Cons ("c", fun () -> Caqti_eio.Stream.Error `Broken_source) in
  (match Db.use db (copy broken) with
   | Error (`Congested `Broken_source) -> ()
   | Error (#Db.error as error) -> fail (Db.error_to_string error)
   | Ok () -> fail "the error of the source is lost");
  (match Db.use db (copy (Caqti_eio.Stream.of_list [ "d"; "a" ])) with
   | Error (#Db.error) -> ()
   | Error (`Congested _) | Ok () -> fail "a row that exists was copied");
  stored db "only the complete copy" [ "a"; "b" ];
  ok (Db.transaction db (fun c -> add c "e"));
  stored db "the next transaction is stored" [ "a"; "b"; "e" ]

(* Every caller waits for the transactions of all others, which takes long on a
   slow disk. *)
let test_domains =
  with_items ~config:{ Db.default_config with acquire_timeout = infinity } @@ fun env db ->
  let fibers = 4 and rounds = 10 in
  let domain name () =
    Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) (fun () ->
      Eio.Fiber.all
        (List.init fibers (fun fiber () ->
           for round = 1 to rounds do
             ok (Db.transaction db (fun c -> add c (Printf.sprintf "%s %d %d" name fiber round)))
           done)))
  in
  Eio.Fiber.all [ domain "first"; domain "second" ];
  check int "every row is stored" (2 * fibers * rounds)
    (ok (Db.use db (fun (module C) -> C.find (one_int "SELECT count(*) FROM items") ())));
  check int "nothing stays lent" 0 (Db.stats db).lent

let health =
  let print ppf = function
    | Kirin.Health.Healthy -> Format.pp_print_string ppf "Healthy"
    | Kirin.Health.Degraded text -> Format.fprintf ppf "Degraded %S" text
    | Kirin.Health.Unhealthy text -> Format.fprintf ppf "Unhealthy %S" text
  in
  testable print ( = )

let unhealthy = Kirin.Health.Unhealthy "The database does not answer"

let test_after_the_switch backend () =
  with_uri backend @@ fun uri ->
  in_event_loop @@ fun _ env ->
  let db =
    Eio.Switch.run (fun sw ->
      let config = config_for backend Db.default_config in
      let db = ok (Db.connect ~sw ~env ~config uri) in
      check health "before" Kirin.Health.Healthy (Db.health_check db ());
      db)
  in
  (match Db.use db (fun (module C) -> C.find Db.ping_req ()) with
   | Error `Pool_closed -> ()
   | Error error -> fail (Db.error_to_string error)
   | Ok _ -> fail "a closed connection was lent");
  check health "after" unhealthy (Db.health_check db ())

(* Hold the only connection while [f] runs. *)
let while_busy db f =
  let release, set_release = Eio.Promise.create () in
  let held, set_held = Eio.Promise.create () in
  Eio.Fiber.both
    (fun () ->
      ok
        (Db.use db (fun _ ->
           Eio.Promise.resolve set_held ();
           Eio.Promise.await release;
           Ok ())))
    (fun () ->
      Eio.Promise.await held;
      f ();
      Eio.Promise.resolve set_release ())

let test_waiting_has_a_limit backend =
  let clock = Eio_mock.Clock.Mono.make () in
  let config =
    { Db.default_config with max_size = 1; acquire_timeout = 4.0; connect_timeout = 2.0 }
  in
  with_items ~config ~change_env:(with_clock clock)
    (fun _ db ->
      while_busy db (fun () ->
        Eio.Fiber.both
          (fun () ->
            match Db.use db (fun _ -> Ok ()) with
            | Error `Pool_timeout -> ()
            | Ok () | Error _ -> fail "expected Pool_timeout")
          (fun () -> yield (); pass clock 4.0);
        Eio.Fiber.both
          (fun () -> check health "busy" unhealthy (Db.health_check db ()))
          (fun () -> yield (); pass clock 2.0));
      check health "free again" Kirin.Health.Healthy (Db.health_check db ()))
    backend

let common backend =
  let case name f = test_case name `Quick (f backend) in
  [
    case "rows" test_rows;
    case "commit" test_commit;
    case "an error of the app rolls back" test_error_of_the_app;
    case "an exception rolls back" test_exception;
    case "cancelled during a statement" test_cancelled_during_a_statement;
    case "cancelled between statements" test_cancelled_between_statements;
    case "the cause of a duplicate" test_cause_of_a_duplicate;
    case "ignored error in a transaction" test_ignored_error_in_a_transaction;
    case "commit fails" test_commit_fails;
    case "savepoint" test_savepoint;
    case "BEGIN, COMMIT and ROLLBACK as statements" test_transaction_control;
    case "a savepoint without a transaction" test_savepoint_without_a_transaction;
    case "several statements in one request" test_several_statements_in_a_request;
    case "caught exception in a transaction" test_exception_caught_in_a_transaction;
    case "transaction left open" test_transaction_left_open;
    case "misused transaction" test_misused_transaction;
    case "with_transaction" test_with_transaction;
    case "iter_s may use the connection" test_iter_s_may_use_the_connection;
    case "populate" test_populate;
    case "two domains" test_domains;
    case "after the switch has ended" test_after_the_switch;
    case "waiting has a limit" test_waiting_has_a_limit;
  ]

(* {1 PostgreSQL: what happens to the session on the server} *)

type postgres = {
  admin : Db.t;  (* a connection of its own, to look from outside *)
  clock : Eio_mock.Clock.Mono.t;
  connect : Db.config -> Db.t;  (* runs on [clock] *)
  sessions : unit -> int;  (* those of [connect], as the server counts them *)
}

let on_postgres ?(backend = Postgres) f () =
  with_uri backend @@ fun uri ->
  in_event_loop @@ fun _ env ->
  Eio.Switch.run @@ fun sw ->
  let admin = ok (Db.connect ~sw ~env uri) in
  create_items admin;
  let name = Printf.sprintf "kirin test %d %.0f" (Unix.getpid ()) (Unix.gettimeofday () *. 1e3) in
  (* The password is for a key file, which nobody uses here. *)
  let uri =
    Uri.(
      to_string
        (add_query_params' (of_string uri) [ ("application_name", name); ("sslpassword", "hush") ]))
  in
  let clock = Eio_mock.Clock.Mono.make () in
  f
    {
      admin;
      clock;
      connect =
        (fun config ->
          ok (Db.connect ~sw ~env:(with_clock clock env) ~config:(config_for backend config) uri));
      sessions = (fun () -> ok (Db.use admin (fun (module C) -> C.find sessions_named name)));
    }

let session db = ok (Db.use db (fun (module C) -> C.find backend_pid ()))

let end_session t pid =
  ignore (ok (Db.use t.admin (fun (module C) -> C.find terminate pid)) : bool);
  wait_until (fun () -> ok (Db.use t.admin (fun (module C) -> C.find session_exists pid)) = 0)

(* The sessions of two connections that are in use at the same time. *)
let two_sessions db =
  let first_is_busy, set_busy = Eio.Promise.create () in
  let second_is_done, set_done = Eio.Promise.create () in
  Eio.Fiber.pair
    (fun () ->
      ok
        (Db.use db (fun (module C) ->
           let* pid = C.find backend_pid () in
           Eio.Promise.resolve set_busy ();
           Eio.Promise.await second_is_done;
           Ok pid)))
    (fun () ->
      Eio.Promise.await first_is_busy;
      let pid = session db in
      Eio.Promise.resolve set_done ();
      pid)

let test_restart_while_idle =
  on_postgres @@ fun t ->
  let db = t.connect Db.default_config in
  let first, second = two_sessions db in
  end_session t first;
  end_session t second;
  pass t.clock 2.0;
  let next = session db in
  check bool "a new session serves the next caller" true (next <> first && next <> second)

let expect_statement_failed = function
  | Error (`Request_failed _ | `Response_failed _) -> ()
  | Error (#Db.error as error) -> fail (Db.error_to_string error)
  | Ok _ -> fail "expected an error"

let test_broken_connection_is_not_lent_again =
  on_postgres @@ fun t ->
  let db = t.connect { Db.default_config with max_size = 1 } in
  let first = session db in
  let held, set_held = Eio.Promise.create () in
  let (), next =
    Eio.Fiber.pair
      (fun () ->
        expect_statement_failed
          (Db.use db (fun (module C) ->
             Eio.Promise.resolve set_held ();
             end_session t first;
             C.find backend_pid ())))
      (fun () -> Eio.Promise.await held; session db)
  in
  check bool "a new session serves the caller that waited" true (next <> first)

let test_disconnect =
  on_postgres @@ fun t ->
  let db = t.connect Db.default_config in
  let first = session db in
  ok (Db.transaction db (fun ((module C) as c) -> C.disconnect (); add c "a"));
  check bool "a new session serves the next caller" true (session db <> first);
  stored db "the transaction was committed before" [ "a" ]

(* Caqti alone connects again, repeats COMMIT there and reports success. *)
let test_session_lost_before_commit backend =
  on_postgres ~backend @@ fun t ->
  let db = t.connect Db.default_config in
  expect_statement_failed
    (Db.transaction db (fun ((module C) as c) ->
       let* () = add c "a" in
       let* pid = C.find backend_pid () in
       end_session t pid;
       Ok ()));
  stored t.admin "nothing" []

let test_session_lost_in_a_transaction backend =
  on_postgres ~backend @@ fun t ->
  let db = t.connect Db.default_config in
  expect_statement_failed
    (Db.transaction db (fun ((module C) as c) ->
       let* () = add c "a" in
       let* pid = C.find backend_pid () in
       end_session t pid;
       expect_statement_failed (add c "b");
       expect_statement_failed (add c "c");
       Ok ()));
  stored t.admin "no part of it" []

(* What [f] writes to the log. *)
let logged f =
  let path = Filename.temp_file "kirin_test" ".log" in
  Fun.protect
    ~finally:(fun () -> Sys.remove path)
    (fun () ->
      Out_channel.with_open_bin path (fun output ->
        Kirin.Logger.configure ~output ();
        Fun.protect ~finally:(fun () -> Kirin.Logger.configure ~output:stderr ()) f);
      In_channel.with_open_bin path In_channel.input_all)

let test_rollback_fails =
  on_postgres @@ fun t ->
  let db = t.connect Db.default_config in
  let log =
    logged (fun () ->
      expect_statement_failed
        (Db.transaction db (fun (module C) ->
           let* pid = C.find backend_pid () in
           end_session t pid;
           C.find backend_pid ())))
  in
  check bool ("its error is in the log: " ^ log) true (contains log "ROLLBACK");
  check bool ("no password in " ^ log) false (contains log "hush")

let test_the_connection_survives =
  on_postgres @@ fun t ->
  let db = t.connect Db.default_config in
  let first = session db in
  for _ = 1 to 3 do
    cancel_after_start (fun started ->
      ignore
        (Db.use db (fun (module C) -> started (); C.find (slow Postgres) ())
         : (int, Db.error) result))
  done;
  check int "the same session" first (session db);
  (match Db.use db (fun _ -> raise Not_found) with
   | Ok () | Error _ -> fail "the exception is gone"
   | exception Not_found -> ());
  check int "and after an exception" first (session db);
  check int "sessions on the server" 1 (t.sessions ())

let test_statement_timeout =
  on_postgres @@ fun t ->
  let db = t.connect Db.default_config in
  let first = session db in
  expect_statement_failed
    (Db.use db (fun (module C) ->
       let* () = C.set_statement_timeout (Some 1.0) in
       C.find (one_int "SELECT 1 FROM pg_sleep(20)") ()));
  check int "only the statement is lost" first (session db)

let test_no_statement_timeout =
  on_postgres @@ fun t ->
  let db = t.connect Db.default_config in
  let started, set_started = Eio.Promise.create () in
  Eio.Fiber.both
    (fun () ->
      ok
        (Db.transaction db (fun (module C) ->
           let* () = C.set_statement_timeout None in
           Eio.Promise.resolve set_started ();
           let* (_ : int) = C.find (slow Postgres) () in
           Ok ())))
    (fun () -> Eio.Promise.await started; yield (); pass t.clock 86400.0)

(* The clock of the client reaches the limit while the server sleeps. The limit
   of the transaction before that has ended with it. *)
let test_server_that_does_not_answer =
  on_postgres @@ fun t ->
  let db = t.connect { Db.default_config with statement_timeout = 20.0 } in
  let first = session db in
  let started, set_started = Eio.Promise.create () in
  Eio.Fiber.both
    (fun () ->
      expect_statement_failed
        (Db.use db (fun (module C) ->
           let* () = C.with_transaction (fun () -> C.set_statement_timeout None) in
           Eio.Promise.resolve set_started ();
           expect_statement_failed (C.find (one_int "SELECT 1 FROM pg_sleep(5)") ());
           C.find backend_pid ())))
    (fun () -> Eio.Promise.await started; yield (); pass t.clock 25.0);
  check bool "a new session serves the next caller" true (session db <> first)

(* The server falls silent, and nothing tells the client. *)
let with_silent_server f () =
  with_uri Postgres @@ fun uri ->
  in_event_loop @@ fun full_env env ->
  with_relay full_env uri @@ fun uri cut ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio_mock.Clock.Mono.make () in
  let db = ok (Db.connect ~sw ~env:(with_clock clock env) uri) in
  f db ~cut ~pass:(pass clock)

let test_silent_while_idle =
  with_silent_server @@ fun db ~cut ~pass ->
  let first = session db in
  cut ();
  pass 2.0;
  Eio.Fiber.both
    (fun () -> check bool "a new session serves the caller" true (session db <> first))
    (fun () -> yield (); pass 5.0)

let test_silent_in_a_transaction =
  with_silent_server @@ fun db ~cut ~pass ->
  let first = session db in
  let is_silent, set_silent = Eio.Promise.create () in
  Eio.Fiber.both
    (fun () ->
      match
        Db.transaction db (fun (module C) ->
          let* () = C.set_statement_timeout None in
          cut ();
          Eio.Promise.resolve set_silent ();
          Error `Stop)
      with
      | Error `Stop -> ()
      | Ok () | Error #Db.error -> fail "the error is lost")
    (fun () -> Eio.Promise.await is_silent; yield (); pass 20.0);
  check bool "a new session serves the next caller" true (session db <> first)

let test_idle_connections_are_closed =
  on_postgres @@ fun t ->
  let db = t.connect { Db.default_config with idle_timeout = 60.0 } in
  ignore (two_sessions db : int * int);
  check int "two sessions" 2 (t.sessions ());
  pass t.clock 60.0;
  wait_until (fun () -> t.sessions () = 0)

let test_max_age =
  on_postgres @@ fun t ->
  let db = t.connect { Db.default_config with max_age = 60.0 } in
  let first = session db in
  pass t.clock 59.0;
  yield ();
  check int "the same session" first (session db);
  pass t.clock 1.0;
  yield ();
  check bool "a new one, although the first still works" true (session db <> first)

let test_max_size =
  on_postgres @@ fun t ->
  let db = t.connect { Db.default_config with max_size = 2 } in
  let first, second = two_sessions db in
  check bool "two at the same time" true (first <> second);
  let sessions = Eio.Fiber.List.map (fun _ -> session db) (List.init 6 Fun.id) in
  check (list int) "they serve six callers at once" []
    (List.filter (fun pid -> pid <> first && pid <> second) sessions);
  check int "sessions on the server" 2 (t.sessions ())

let test_prepared_statements backend expected =
  on_postgres ~backend @@ fun t ->
  let db = t.connect { Db.default_config with max_size = 1 } in
  ok (Db.transaction db (fun c -> add c "a"));
  stored db "it works" [ "a" ];
  let count = Db.Request.create ~oneshot:true Db.Type.unit Db.Type.int Caqti_mult.one
      (fun _ -> Caqti_query.of_string_exn "SELECT count(*) FROM pg_prepared_statements") in
  let left = ok (Db.use db (fun (module C) -> C.find count ())) in
  check bool (Printf.sprintf "%d statements are kept" left) expected (left > 0)

let limit_of (module C : Db.CONNECTION) =
  ok (C.find (one_text "SELECT current_setting('statement_timeout')") ())

let test_time_limit_is_restored =
  on_postgres @@ fun t ->
  let db = t.connect { Db.default_config with max_size = 1 } in
  let current () = ok (Db.use db (fun c -> Ok (limit_of c))) in
  check string "from the config" "15s" (current ());
  ok
    (Db.use db (fun ((module C) as c) ->
       let* () = C.set_statement_timeout (Some 60.0) in
       check string "changed" "1min" (limit_of c);
       let* () = C.set_statement_timeout None in
       check string "switched off" "0" (limit_of c);
       Ok ()));
  check string "restored for the next caller" "15s" (current ());
  ok
    (Db.use db (fun ((module C) as c) ->
       let* () =
         C.with_transaction (fun () ->
           let* () = C.set_statement_timeout (Some 90.0) in
           check string "changed in the transaction" "90s" (limit_of c);
           Ok ())
       in
       check string "restored after it" "15s" (limit_of c);
       Ok ()))

(* A proxy would give the setting to other clients. *)
let test_no_settings_without_prepared_statements =
  on_postgres ~backend:Postgres_unprepared @@ fun t ->
  let db = t.connect Db.default_config in
  let limits c = ok (Db.use db (fun connection -> c connection; Ok (limit_of connection))) in
  check string "what the server is configured for" "0" (limits ignore);
  check string "after a call" "0"
    (limits (fun (module C) -> ok (C.set_statement_timeout (Some 60.0))))

let test_isolation =
  on_postgres @@ fun t ->
  let db = t.connect Db.default_config in
  let level ?isolation () =
    ok
      (Db.transaction db ?isolation (fun (module C) ->
         C.find (one_text "SELECT current_setting('transaction_isolation')") ()))
  in
  check string "serializable" "serializable" (level ~isolation:Db.Serializable ());
  check string "repeatable read" "repeatable read" (level ~isolation:Db.Repeatable_read ());
  check string "read committed" "read committed" (level ~isolation:Db.Read_committed ());
  check string "what the server is configured for" "read committed" (level ())

(* {1 SQLite} *)

let test_memory_database_stays =
  let clock = Eio_mock.Clock.Mono.make () in
  with_items ~change_env:(with_clock clock)
    (fun _ db ->
      ok (Db.use db (fun c -> add c "a"));
      check_raises "an exception" Handler_bug (fun () ->
        ok (Db.use db (fun _ -> raise Handler_bug)));
      cancel_after_start (fun started ->
        ignore
          (Db.use db (fun (module C) -> started (); C.find (slow Sqlite_memory) ())
           : (int, Db.error) result));
      pass clock 86400.0;
      yield ();
      stored db "after an exception, a cancellation and a day without a caller" [ "a" ])
    Sqlite_memory

(* INSERT OR ROLLBACK, like a full disk, ends the whole transaction. *)
let test_transaction_ended_by_sqlite =
  with_items
    (fun _ db ->
      ok (Db.use db (fun c -> add c "taken"));
      let end_transaction (module C : Db.CONNECTION) =
        C.exec (command "INSERT OR ROLLBACK INTO items (name) VALUES ('taken')") ()
      in
      expect_violation (Db.transaction db (fun c -> let* () = add c "new" in end_transaction c));
      stored db "the database is still there" [ "taken" ];
      let result =
        Db.transaction db (fun c ->
          let* () = add c "new" in
          expect_violation (end_transaction c);
          add c "later")
      in
      stored_as_reported db result ~if_ok:[ "later"; "new"; "taken" ] ~if_error:[ "taken" ];
      check_raises "an exception after it" Handler_bug (fun () ->
        ok (Db.transaction db (fun c -> expect_violation (end_transaction c); raise Handler_bug)));
      ok
        (Db.use db (fun ((module C) as c) ->
           let* () = C.start () in
           expect_violation (end_transaction c);
           expect_statement_failed (add c "later");
           expect_statement_failed (C.commit ());
           let* () = C.rollback () in
           let* () = C.start () in
           let* () = add c "next" in
           C.commit ()));
      stored db "the next transaction is stored" [ "next"; "taken" ])
    Sqlite_memory

(* SQLite refuses two of them in a transaction, and ignores the pragma about
   foreign keys. *)
let test_statements_outside_a_transaction =
  with_items
    (fun _ db ->
      let foreign_keys (module C : Db.CONNECTION) =
        ok (C.find (one_int "PRAGMA foreign_keys") ())
      in
      ok
        (Db.use db (fun ((module C) as c) ->
           check int "off at first" 0 (foreign_keys c);
           let* () = C.exec (command "PRAGMA foreign_keys = ON") () in
           C.exec (command "VACUUM") ()));
      ok
        (Db.transaction db (fun c ->
           List.iter
             (fun sql -> refused sql ~because:"Kirin_db.use" c (command sql))
             [ "VACUUM"; "PRAGMA foreign_keys = OFF"; "PRAGMA journal_mode = WAL" ];
           check int "on" 1 (foreign_keys c);
           add c "a"));
      stored db "the transaction goes on" [ "a" ])
    Sqlite_file

(* Two databases on one file stand for two programs. *)
let with_two_programs ?(config = Db.default_config) f () =
  with_uri Sqlite_file @@ fun uri ->
  in_event_loop @@ fun _ env ->
  Eio.Switch.run @@ fun sw ->
  let first = ok (Db.connect ~sw ~env ~config uri) in
  let second = ok (Db.connect ~sw ~env ~config uri) in
  create_items first;
  f first second

let test_two_programs_read_and_write =
  with_two_programs @@ fun first second ->
  let add_next db =
    ok
      (Db.transaction db (fun ((module C) as c) ->
         let* count = C.find (one_int "SELECT count(*) FROM items") () in
         yield ();
         add c (string_of_int count)))
  in
  Eio.Fiber.both (fun () -> add_next first) (fun () -> add_next second);
  stored first "each saw what the other had stored" [ "0"; "1" ]

let test_waiting_for_a_lock_has_a_limit =
  with_two_programs ~config:{ Db.default_config with statement_timeout = 0.05 }
  @@ fun first second ->
  check int "milliseconds" 50
    (ok (Db.use second (fun (module C) -> C.find (one_int "PRAGMA busy_timeout") ())));
  ok
    (Db.transaction first (fun c ->
       let* () = add c "a" in
       expect_statement_failed (Db.transaction second (fun c -> add c "b"));
       Ok ()));
  stored second "the other program is not harmed" [ "a" ]

let () =
  let case name f = test_case name `Quick f in
  run "Db"
    [
      ("SQLite in memory", common Sqlite_memory);
      ("SQLite file", common Sqlite_file);
      ("PostgreSQL", common Postgres);
      ("PostgreSQL without prepared statements", common Postgres_unprepared);
      ("PgBouncer in transaction mode", common Pgbouncer);
      ( "PostgreSQL sessions",
        [
          case "server restarted while idle" test_restart_while_idle;
          case "a broken connection is not lent again" test_broken_connection_is_not_lent_again;
          case "disconnect" test_disconnect;
          case "lost before COMMIT" (test_session_lost_before_commit Postgres);
          case "lost before COMMIT, unprepared" (test_session_lost_before_commit Postgres_unprepared);
          case "lost in a transaction" (test_session_lost_in_a_transaction Postgres);
          case "lost in a transaction, unprepared"
            (test_session_lost_in_a_transaction Postgres_unprepared);
          case "ROLLBACK fails" test_rollback_fails;
          case "cancellations and exceptions keep it" test_the_connection_survives;
          case "statement_timeout" test_statement_timeout;
          case "no statement_timeout" test_no_statement_timeout;
          case "a server that does not answer" test_server_that_does_not_answer;
          case "silent while idle" test_silent_while_idle;
          case "silent in a transaction" test_silent_in_a_transaction;
          case "idle_timeout" test_idle_connections_are_closed;
          case "max_age" test_max_age;
          case "max_size" test_max_size;
          case "prepared statements" (test_prepared_statements Postgres true);
          case "no prepared statements" (test_prepared_statements Postgres_unprepared false);
          case "the time limit is restored" test_time_limit_is_restored;
          case "no settings without prepared statements"
            test_no_settings_without_prepared_statements;
          case "isolation" test_isolation;
        ] );
      ( "SQLite only",
        [
          case "a database in memory stays" test_memory_database_stays;
          case "a transaction that SQLite has ended" test_transaction_ended_by_sqlite;
          case "outside a transaction only" test_statements_outside_a_transaction;
          case "two programs read and write" test_two_programs_read_and_write;
          case "waiting for a lock has a limit" test_waiting_for_a_lock_has_a_limit;
        ] );
    ]
