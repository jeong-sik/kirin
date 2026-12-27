(** Kirin_db.Migrate on SQLite and PostgreSQL. See {!Db_support} for the databases. *)

open Alcotest
open Db_support
module Migrate = Kirin_db.Migrate

(* An empty database, and a function that opens it once more, like another
   program would. Nobody else can open one in memory. *)
let with_programs ?(config = Db.default_config) ?settings f backend () =
  with_uri ?settings backend @@ fun uri ->
  in_event_loop @@ fun _ env ->
  Eio.Switch.run @@ fun sw ->
  let open_it () = ok (Db.connect ~sw ~env ~config:(config_for backend config) uri) in
  let db = open_it () in
  f backend db (fun () -> if backend = Sqlite_memory then db else open_it ())

let with_database ?config f = with_programs ?config (fun backend db _ -> f backend db)

let execute db sql = ok (Db.use db (fun (module C) -> C.exec (command sql) ()))
let ints db sql =
  ok (Db.use db (fun (module C) -> C.collect_list (Db.collect_req Db.Type.unit Db.Type.int sql) ()))

let has_table backend db name =
  let sql =
    if is_postgres backend then "SELECT to_regclass(?) IS NOT NULL"
    else "SELECT EXISTS (SELECT 1 FROM sqlite_master WHERE name = ?)"
  in
  ok (Db.use db (fun (module C) -> C.find (Db.find_req Db.Type.string Db.Type.bool sql) name))

let migration version up = Migrate.migration ~version ~name:(Printf.sprintf "m%d" version) ~up
let create version table =
  migration version (Printf.sprintf "CREATE TABLE %s (x INTEGER)" table) ~down:("DROP TABLE " ^ table)

let versions = list int

let expect message expected = function
  | Ok finished -> check versions message expected finished
  | Error failure -> fail (Migrate.failure_to_string failure)

let error : Migrate.error testable =
  testable (fun ppf error -> Format.pp_print_string ppf (Migrate.error_to_string error)) ( = )

let result_of value = result value error

(* The call failed with this error before it changed anything. *)
let expect_refusal message expected = function
  | Ok finished -> failf "%s: Ok, %d finished" message (List.length finished)
  | Error { Migrate.finished; error = actual } ->
    check versions message [] finished;
    check error message expected actual

let expect_failed message ~finished version = function
  | Ok _ -> failf "%s: Ok" message
  | Error { Migrate.finished = actual; error = Migrate.Migration_failed { version = failed; _ } } ->
    check versions message finished actual;
    check int message version failed
  | Error failure -> failf "%s: %s" message (Migrate.failure_to_string failure)

let expect_marked message expected result =
  check (result_of versions) message expected result

let applied_versions db = ints db "SELECT version FROM _kirin_migrations ORDER BY version"

(* {1 Applying} *)

(* Everything that contains a semicolon which does not end a statement. *)
let script_with_a_function backend =
  if is_postgres backend then
    {|CREATE TABLE a (x int, note text); -- one; two
      CREATE FUNCTION fill() RETURNS trigger LANGUAGE plpgsql AS $body$
        BEGIN NEW.note := 'a;b?' || coalesce($$;$$, ''); RETURN NEW; END;
      $body$;
      CREATE TRIGGER t BEFORE INSERT ON a FOR EACH ROW EXECUTE FUNCTION fill();
      CREATE FUNCTION twice(int) RETURNS int LANGUAGE sql AS 'SELECT $1 * 2;';
      INSERT INTO a (x) SELECT twice(21);
      /* done; */|}
  else
    {|CREATE TABLE a (x int, note text); -- one; two
      CREATE TRIGGER t AFTER INSERT ON a BEGIN
        UPDATE a SET note = 'a;b?;' WHERE x = NEW.x; SELECT CASE WHEN 1 THEN 2 END;
      END;
      INSERT INTO a (x) VALUES (42);
      /* done; */|}

let test_several_statements =
  with_database @@ fun backend db ->
  let migrations = [ create 2 "b"; migration 1 (script_with_a_function backend) ~down:"" ] in
  expect "in order of the versions" [ 1; 2 ] (Migrate.up db migrations);
  check (list string) "every statement ran" [ "a;b?;" ]
    (ok (Db.use db (fun (module C) -> C.collect_list (text_rows "SELECT note FROM a WHERE x = 42") ())));
  check bool "the second one" true (has_table backend db "b");
  expect "nothing to do" [] (Migrate.up db migrations)

(* It is an operator of PostgreSQL, but a parameter in a request of Caqti. *)
let test_question_mark =
  with_database @@ fun _ db ->
  expect "the operator of jsonb" [ 1 ]
    (Migrate.up db [ migration 1 "CREATE TABLE a (tags jsonb CHECK (tags ? 'name'))" ~down:"" ])

let test_rows_are_ignored =
  with_database @@ fun _ db ->
  expect "a script with queries" [ 1 ]
    (Migrate.up db
       [ migration 1 "SELECT 1; CREATE TABLE a (x int); SELECT 2 UNION SELECT 3; INSERT INTO a VALUES (1) RETURNING x"
           ~down:"" ]);
  check versions "the last statement counts too" [ 1 ] (ints db "SELECT x FROM a")

let test_a_failure_leaves_nothing =
  with_database @@ fun backend db ->
  let second up = [ create 1 "a"; migration 2 up ~down:""; create 3 "c" ] in
  expect_failed "the second one" ~finished:[ 1 ] 2
    (Migrate.up db (second "CREATE TABLE b (x INTEGER); INSERT INTO nowhere VALUES (1)"));
  check bool "its first statement is taken back" false (has_table backend db "b");
  check versions "only the first is recorded" [ 1 ] (applied_versions db);
  expect "with the script repaired" [ 2; 3 ] (Migrate.up db (second "CREATE TABLE b (x INTEGER)"))

(* The mark that editors on Windows write at the start of a file. PostgreSQL
   refuses it. SQLite takes it for a blank, but if kirin does not, it cuts a
   trigger at its first semicolon. The checksum is the one of the whole text. *)
let test_byte_order_mark =
  with_database @@ fun backend db ->
  let mark = "\xEF\xBB\xBF" in
  let first_statement =
    if is_postgres backend then "SELECT 1"
    else "CREATE TRIGGER t AFTER INSERT ON a BEGIN SELECT 1; SELECT 2; END"
  in
  let up = mark ^ first_statement ^ "; CREATE TABLE b (x INTEGER)" in
  let marked = migration 2 up ~down:(mark ^ "DROP TABLE b") in
  check string "checksum" (Migrate.compute_checksum up) marked.checksum;
  let migrations = [ create 1 "a"; marked ] in
  expect "up" [ 1; 2 ] (Migrate.up db migrations);
  expect "down" [ 2 ] (Migrate.down db migrations (Migrate.Last 1));
  check bool "the table is gone" false (has_table backend db "b")

let test_date_and_time_as_a_version =
  with_database @@ fun _ db ->
  let migrations = [ create 20261225120000 "a"; create 20261225120001 "b" ] in
  expect "up" [ 20261225120000; 20261225120001 ] (Migrate.up db migrations);
  expect "down" [ 20261225120001 ] (Migrate.down db migrations (Migrate.Down_to 20261225120000));
  check versions "recorded" [ 20261225120000 ] (applied_versions db)

let test_lower_version_later =
  with_database @@ fun _ db ->
  expect "the higher one first" [ 2 ] (Migrate.up db [ create 2 "b" ]);
  expect "then the lower one" [ 1 ] (Migrate.up db [ create 1 "a"; create 2 "b" ])

(* Cancel after 1, 2, 4, ... turns of the event loop, until [up] is faster. *)
let test_cancelled_anywhere =
  with_database @@ fun backend db ->
  let migrations = List.init 4 (fun i -> create (i + 1) (Printf.sprintf "t%d" (i + 1))) in
  let rec attempt turns =
    let finished =
      Eio.Fiber.first
        (fun () -> Result.is_ok (Migrate.up db migrations))
        (fun () -> for _ = 1 to turns do Eio.Fiber.yield () done; false)
    in
    if has_table backend db "_kirin_migrations" then
      List.iter
        (fun (status : Migrate.status) ->
          let table = has_table backend db (Printf.sprintf "t%d" status.version) in
          let recorded = status.state <> Migrate.Pending in
          check bool (Printf.sprintf "version %d after %d turns" status.version turns) recorded table)
        (match Migrate.status db migrations with
         | Ok statuses -> statuses
         | Error error -> fail (Migrate.error_to_string error));
    if not finished then attempt (2 * turns)
  in
  attempt 1;
  check versions "all are applied in the end" [ 1; 2; 3; 4 ] (applied_versions db)

(* {1 Refusals} *)

let test_refusals =
  with_database @@ fun backend db ->
  let first = create 1 "a" and second = create 2 "b" and third = create 3 "c" in
  expect_refusal "two with one version" (Migrate.Duplicate_version 2)
    (Migrate.up db [ first; second; create 2 "c" ]);
  expect "two versions" [ 1; 2 ] (Migrate.up db [ first; second ]);
  let changed = create 1 "another" in
  expect_refusal "a changed script" (Migrate.Changed_script 1) (Migrate.up db [ changed; second; third ]);
  expect_refusal "the same for down" (Migrate.Changed_script 1)
    (Migrate.down db [ changed; second ] (Migrate.Last 1));
  expect_refusal "a version that is not in the list" (Migrate.Unknown_version 1)
    (Migrate.up db [ second; third ]);
  expect_refusal "the same for down" (Migrate.Unknown_version 1) (Migrate.down db [ second ] Migrate.All);
  check bool "nothing was done" false (has_table backend db "c");
  check versions "nothing was recorded" [ 1; 2 ] (applied_versions db);
  let accepted =
    Migrate.migration_with_checksum ~version:1 ~name:"m1" ~up:changed.up ~down:changed.down
      ~checksum:first.checksum
  in
  expect "with the recorded checksum" [ 3 ] (Migrate.up db [ accepted; second; third ])

(* What an old release sees after a newer one, and what it sees if the two do not
   have the same history. *)
let test_unknown_versions =
  with_database @@ fun _ db ->
  let first = create 1 "a" and second = create 2 "b" and fourth = create 4 "d" in
  expect "the new release" [ 1; 2; 4 ] (Migrate.up db [ first; second; fourth ]);
  let refused message list expected =
    expect_refusal message expected (Migrate.up db list);
    expect_refusal (message ^ ", down") expected (Migrate.down db list Migrate.All);
    expect_marked (message ^ ", marking") (Error expected) (Migrate.mark_applied db ~up_to:9 list)
  in
  refused "an old release" [ first ] (Migrate.Newer_version 4);
  refused "a changed script counts first" [ create 1 "x"; second ] (Migrate.Changed_script 1);
  refused "a gap" [ first; fourth ] (Migrate.Unknown_version 2);
  refused "a migration that is not applied" [ create 0 "z"; first; second ]
    (Migrate.Unknown_version 4);
  refused "a higher one" [ first; second; create 5 "e" ] (Migrate.Unknown_version 4)

let test_mark_applied =
  with_database @@ fun backend db ->
  execute db "CREATE TABLE a (x INTEGER)";
  let migrations = [ create 3 "c"; create 1 "a"; create 2 "b" ] in
  expect_failed "the table is there already" ~finished:[] 1 (Migrate.up db migrations);
  expect_marked "the first one" (Ok [ 1 ]) (Migrate.mark_applied db ~up_to:1 migrations);
  expect_marked "the first two" (Ok [ 2 ]) (Migrate.mark_applied db ~up_to:2 migrations);
  expect_marked "nothing new" (Ok []) (Migrate.mark_applied db ~up_to:2 migrations);
  check bool "no script ran" false (has_table backend db "b");
  expect "the last one" [ 3 ] (Migrate.up db migrations);
  check versions "all are recorded" [ 1; 2; 3 ] (applied_versions db)

let test_scripts_that_cannot_run =
  with_database @@ fun backend db ->
  let first = create 1 "a" in
  let refused message up expected =
    expect_refusal message expected (Migrate.up db [ first; migration 2 up ~down:"" ]);
    check bool "the first one did not run either" false (has_table backend db "a")
  in
  refused "an open quote" "SELECT 1;\nSELECT 'a" (Migrate.No_end { version = 2; line = 2; opened_by = "'" });
  refused "a transaction" "SELECT 1;\n\nBEGIN; SELECT 1; COMMIT"
    (Migrate.Transaction_control { version = 2; line = 3 });
  expect "savepoints are fine" [ 1; 2 ]
    (Migrate.up db
       [ first;
         migration 2 "SAVEPOINT s; CREATE TABLE b (x INTEGER); ROLLBACK TO s; RELEASE s" ~down:"" ]);
  check bool "and work" false (has_table backend db "b")

(* {1 Rolling back} *)

let test_down =
  with_database @@ fun backend db ->
  let migrations = List.init 6 (fun i -> create (i + 1) (Printf.sprintf "t%d" (i + 1))) in
  expect "up" [ 1; 2; 3; 4; 5; 6 ] (Migrate.up db migrations);
  expect "none" [] (Migrate.down db migrations (Migrate.Last 0));
  expect "the last one" [ 6 ] (Migrate.down db migrations (Migrate.Last 1));
  check bool "its table is gone" false (has_table backend db "t6");
  expect "the last two" [ 5; 4 ] (Migrate.down db migrations (Migrate.Last 2));
  expect "down to a version" [ 3 ] (Migrate.down db migrations (Migrate.Down_to 2));
  expect "all" [ 2; 1 ] (Migrate.down db migrations Migrate.All);
  check versions "no record is left" [] (applied_versions db);
  check_raises "a negative number"
    (Invalid_argument "Kirin_db.Migrate.down: Last needs a number that is not negative") (fun () ->
      ignore (Migrate.down db migrations (Migrate.Last (-1))));
  expect "up again" [ 1; 2; 3; 4; 5; 6 ] (Migrate.up db migrations)

let test_down_fails =
  with_database @@ fun backend db ->
  let migrations =
    [ create 1 "a"; migration 2 "CREATE TABLE b (x INTEGER)" ~down:"DROP TABLE b; DROP TABLE nowhere";
      create 3 "c" ]
  in
  expect "up" [ 1; 2; 3 ] (Migrate.up db migrations);
  expect_failed "the second one" ~finished:[ 3 ] 2 (Migrate.down db migrations Migrate.All);
  check bool "its first statement is taken back" true (has_table backend db "b");
  check versions "it is still recorded" [ 1; 2 ] (applied_versions db)

(* {1 Status} *)

let test_status =
  with_database @@ fun backend db ->
  let states migrations =
    match Migrate.status db migrations with
    | Error error -> fail (Migrate.error_to_string error)
    | Ok statuses ->
      List.map
        (fun (status : Migrate.status) ->
          let state =
            match status.state with
            | Migrate.Pending -> "pending"
            | Migrate.Applied (Some _) -> "applied"
            | Migrate.Changed (Some _) -> "changed"
            | Migrate.Unknown (Some _) -> "unknown"
            | Migrate.(Applied None | Changed None | Unknown None) -> "no time"
          in
          (status.version, status.name ^ " " ^ state))
        statuses
  in
  let states_are = check (list (pair int string)) in
  let first = create 1 "a" and second = create 2 "b" and third = create 3 "c" in
  states_are "before the first use" [ (1, "m1 pending"); (2, "m2 pending") ] (states [ second; first ]);
  check bool "it did not create the table" false (has_table backend db "_kirin_migrations");
  expect "up" [ 1; 2 ] (Migrate.up db [ first; second ]);
  states_are "after it"
    [ (1, "m1 unknown"); (2, "m2 changed"); (3, "m3 pending") ]
    (states [ create 2 "another"; third ]);
  states_are "in the usual case" [ (1, "m1 applied"); (2, "m2 applied") ] (states [ first; second ])

(* The table and the checksums of kirin 2 stay valid. *)
let test_table_of_kirin_2 =
  with_database @@ fun backend db ->
  check string "MD5" "b1698e52a0f16203489454196a0c6307" (Migrate.compute_checksum "SELECT 1");
  let applied_at =
    if is_postgres backend then "TIMESTAMP WITH TIME ZONE DEFAULT CURRENT_TIMESTAMP"
    else "TEXT DEFAULT (datetime('now'))"
  in
  execute db
    ("CREATE TABLE _kirin_migrations (version INTEGER PRIMARY KEY, name TEXT NOT NULL, checksum TEXT \
      NOT NULL, applied_at " ^ applied_at ^ ")");
  execute db
    "INSERT INTO _kirin_migrations (version, name, checksum) VALUES (1, 'm1', \
     'b1698e52a0f16203489454196a0c6307')";
  expect "only the new one" [ 2 ] (Migrate.up db [ migration 1 "SELECT 1" ~down:""; create 2 "b" ])

(* {1 Two programs at the same time} *)

let counting =
  [
    migration 1 "CREATE TABLE counter (x INTEGER); INSERT INTO counter VALUES (0)" ~down:"";
    migration 2 "UPDATE counter SET x = x + 1" ~down:"UPDATE counter SET x = x - 1";
    migration 3 "UPDATE counter SET x = x + 10" ~down:"UPDATE counter SET x = x - 10";
  ]

let both_at_once first second =
  match Eio.Fiber.pair first second with
  | Ok one, Ok two -> List.sort Int.compare (one @ two)
  | Error failure, _ | _, Error failure -> fail (Migrate.failure_to_string failure)

let test_two_programs =
  with_programs @@ fun _ first open_it ->
  let second = open_it () in
  check versions "each is applied once" [ 1; 2; 3 ]
    (both_at_once (fun () -> Migrate.up first counting) (fun () -> Migrate.up second counting));
  check versions "and has an effect once" [ 11 ] (ints first "SELECT x FROM counter");
  check versions "each is rolled back once" [ 2; 3 ]
    (both_at_once
       (fun () -> Migrate.down first counting (Migrate.Down_to 1))
       (fun () -> Migrate.down second counting (Migrate.Down_to 1)));
  check versions "and has an effect once" [ 0 ] (ints first "SELECT x FROM counter")

(* What to do is decided once, at the start. The scripts of this test do what
   another program could do after that. *)
let test_another_program_was_faster =
  with_database @@ fun _ db ->
  let second = create 2 "b" in
  let first =
    migration 1 ~down:""
      (Printf.sprintf
         "%s; INSERT INTO _kirin_migrations (version, name, checksum) VALUES (2, '%s', '%s')"
         second.up second.name second.checksum)
  in
  let third =
    migration 3 "CREATE TABLE c (x INTEGER)"
      ~down:(second.down ^ "; DELETE FROM _kirin_migrations WHERE version = 2")
  in
  let migrations = [ first; second; third ] in
  expect "the second one is applied already" [ 1; 3 ] (Migrate.up db migrations);
  expect "and is rolled back already" [ 3; 1 ] (Migrate.down db migrations Migrate.All)

(* {1 PostgreSQL} *)

let test_settings_do_not_leak =
  with_database @@ fun _ db ->
  let time_limit () =
    ok
      (Db.use db (fun (module C) ->
         C.find (one_text "SELECT current_setting('statement_timeout')") ()))
  in
  let before = time_limit () in
  let change = "SET search_path TO nowhere; SET statement_timeout = '7min'" in
  expect "up" [ 1; 2 ]
    (Migrate.up db
       [ migration 1 ("CREATE TABLE a (x int); " ^ change) ~down:"";
         Migrate.without_transaction (migration 2 change ~down:"") ]);
  check versions "the pool still finds the table" [] (ints db "SELECT x FROM a");
  check string "and has its time limit" before (time_limit ());
  check int "no connection stays lent" 0 (Db.stats db).lent

let test_no_time_limit =
  with_database @@ fun _ db ->
  execute db "CREATE TABLE seen (statement_timeout text)";
  let look version =
    migration version "INSERT INTO seen SELECT current_setting('statement_timeout')" ~down:""
  in
  expect "in a transaction and outside" [ 1; 2 ]
    (Migrate.up db [ look 1; Migrate.without_transaction (look 2) ]);
  check (list string) "0 means none" [ "0"; "0" ]
    (ok (Db.use db (fun (module C) -> C.collect_list (text_rows "SELECT * FROM seen") ())))

(* While a script runs outside of a transaction, another connection holds the
   lock and does nothing. This server closes such connections after a minute. The
   connection with the lock also writes the record, and the last column shows
   the limit that it has then. *)
let test_lock_outlives_a_long_script =
  with_programs ~settings:[ ("idle_in_transaction_session_timeout", "60000") ] @@ fun _ db _ ->
  execute db
    "CREATE TABLE _kirin_migrations (version BIGINT PRIMARY KEY, name TEXT NOT NULL, checksum TEXT \
     NOT NULL, applied_at TIMESTAMP WITH TIME ZONE, idle_limit TEXT DEFAULT \
     current_setting('idle_in_transaction_session_timeout'))";
  expect "up" [ 1 ] (Migrate.up db [ Migrate.without_transaction (create 1 "a") ]);
  check (list string) "0 means none" [ "0" ]
    (ok
       (Db.use db (fun (module C) ->
          C.collect_list (text_rows "SELECT idle_limit FROM _kirin_migrations") ())))

let test_one_connection_is_not_enough =
  with_database ~config:{ Db.default_config with max_size = 1 } @@ fun backend db ->
  expect_refusal "without a transaction" (Migrate.Needs_two_connections 2)
    (Migrate.up db [ create 1 "a"; Migrate.without_transaction (create 2 "b") ]);
  check bool "the first one did not run either" false (has_table backend db "a");
  expect "with a transaction" [ 1; 2 ] (Migrate.up db [ create 1 "a"; create 2 "b" ])

(* Closing the connection would undo what comes after a BEGIN. *)
let test_no_transactions_outside_either =
  with_database @@ fun backend db ->
  expect_refusal "a transaction without an end" (Migrate.Transaction_control { version = 1; line = 1 })
    (Migrate.up db
       [ Migrate.without_transaction (migration 1 "BEGIN; CREATE TABLE a (x int)" ~down:"") ]);
  check bool "nothing was done" false (has_table backend db "a")

let index_is_valid =
  "SELECT count(*) FROM pg_index WHERE indexrelid = to_regclass('b_x') AND indisvalid"

let build_index =
  Migrate.without_transaction
    (migration 2 "DROP INDEX CONCURRENTLY IF EXISTS b_x; CREATE INDEX CONCURRENTLY b_x ON b (x)"
       ~down:"DROP INDEX CONCURRENTLY IF EXISTS b_x")

(* PostgreSQL builds the index only after the end of every older transaction
   that holds a snapshot. Neither the program that waits nor the transaction with
   the lock may hold one, also where transactions keep theirs by default. *)
let test_index_with_two_programs isolation =
  with_programs
    ~config:{ Db.default_config with max_size = 2 }
    ~settings:[ ("default_transaction_isolation", isolation) ]
  @@ fun _ first open_it ->
  let second = open_it () in
  let migrations =
    [ migration 1 "CREATE TABLE b (x int); INSERT INTO b SELECT generate_series(1, 20000)" ~down:"DROP TABLE b";
      build_index ]
  in
  check versions "each once" [ 1; 2 ]
    (both_at_once (fun () -> Migrate.up first migrations) (fun () -> Migrate.up second migrations));
  check versions "the index works" [ 1 ] (ints first index_is_valid);
  expect "and back" [ 2 ] (Migrate.down first migrations (Migrate.Last 1));
  check versions "the index is gone" [ 0 ] (ints first index_is_valid)

let test_failure_without_transaction =
  with_database @@ fun _ db ->
  let table rows = migration 1 ("CREATE TABLE b (x int); INSERT INTO b VALUES " ^ rows) ~down:"" in
  let unique =
    Migrate.without_transaction
      (migration 2 "DROP INDEX CONCURRENTLY IF EXISTS b_x; CREATE UNIQUE INDEX CONCURRENTLY b_x ON b (x)"
         ~down:"")
  in
  let migrations = [ table "(1), (1)"; unique ] in
  expect_failed "two equal rows" ~finished:[ 1 ] 2 (Migrate.up db migrations);
  check versions "it is not recorded" [ 1 ] (applied_versions db);
  check versions "the broken index stays" [ 0; 1 ]
    (List.sort Int.compare
       (ints db index_is_valid @ ints db "SELECT count(*) FROM pg_class WHERE oid = to_regclass('b_x')"));
  execute db "DELETE FROM b";
  expect "the next run repairs it" [ 2 ] (Migrate.up db migrations);
  check versions "the index works" [ 1 ] (ints db index_is_valid)

(* COPY leaves the connection waiting for rows, or full of them. *)
let test_copy_fails =
  with_database @@ fun _ db ->
  execute db "CREATE TABLE a (x int)";
  List.iter
    (fun copy ->
      let migration = migration 1 copy ~down:"" in
      expect_failed copy ~finished:[] 1 (Migrate.up db [ migration ]);
      expect_failed (copy ^ ", outside") ~finished:[] 1
        (Migrate.up db [ Migrate.without_transaction migration ]);
      check versions "it is not recorded" [] (applied_versions db))
    [ "COPY a FROM STDIN"; "COPY a TO STDOUT"; "COPY a FROM STDIN; SELECT 1" ]

(* {1 SQLite} *)

let test_sqlite_needs_transactions =
  with_database @@ fun _ db ->
  expect_refusal "without a transaction" (Migrate.Needs_postgresql 2)
    (Migrate.up db [ create 1 "a"; Migrate.without_transaction (create 2 "b") ])

(* Without the refusal, [up] would succeed and delete the post. *)
let test_statements_outside_a_transaction =
  with_database @@ fun _ db ->
  List.iter (execute db)
    [ "PRAGMA foreign_keys = ON"; "CREATE TABLE users (id INTEGER PRIMARY KEY)";
      "CREATE TABLE posts (author INTEGER REFERENCES users ON DELETE CASCADE)";
      "INSERT INTO users VALUES (1)"; "INSERT INTO posts VALUES (1)" ];
  let refused script line =
    expect_refusal script (Migrate.Outside_transaction { version = 1; line })
      (Migrate.up db [ migration 1 script ~down:"" ])
  in
  refused
    "CREATE TABLE new (id INTEGER PRIMARY KEY);\n\
     PRAGMA foreign_keys = OFF; INSERT INTO new SELECT id FROM users; DROP TABLE users;\n\
     ALTER TABLE new RENAME TO users; PRAGMA foreign_keys = ON" 2;
  refused "SELECT 1; VACUUM" 1;
  refused "PRAGMA journal_mode = WAL" 1;
  check versions "the post is still there" [ 1 ] (ints db "SELECT author FROM posts")

let common backend =
  let case name f = test_case name `Quick (f backend) in
  [
    case "several statements" test_several_statements;
    case "rows are ignored" test_rows_are_ignored;
    case "a failure leaves nothing" test_a_failure_leaves_nothing;
    case "a byte order mark" test_byte_order_mark;
    case "a date and time as a version" test_date_and_time_as_a_version;
    case "a lower version later" test_lower_version_later;
    case "cancelled anywhere" test_cancelled_anywhere;
    case "refusals" test_refusals;
    case "unknown versions" test_unknown_versions;
    case "mark_applied" test_mark_applied;
    case "scripts that cannot run" test_scripts_that_cannot_run;
    case "down" test_down;
    case "down fails" test_down_fails;
    case "status" test_status;
    case "the table of kirin 2" test_table_of_kirin_2;
    case "two programs" test_two_programs;
    case "another program was faster" test_another_program_was_faster;
  ]

let on_postgresql backend =
  let case name f = test_case name `Quick (f backend) in
  [
    case "a question mark" test_question_mark;
    case "settings do not leak" test_settings_do_not_leak;
    case "no time limit" test_no_time_limit;
    case "the lock outlives a long script" test_lock_outlives_a_long_script;
    case "one connection is not enough" test_one_connection_is_not_enough;
    case "no transactions outside either" test_no_transactions_outside_either;
    case "an index with two programs" (test_index_with_two_programs "read\\ committed");
    case "an index, serializable by default" (test_index_with_two_programs "serializable");
    case "a failure without a transaction" test_failure_without_transaction;
    case "COPY fails" test_copy_fails;
  ]

let () =
  run "Migrate"
    [
      ("SQLite in memory", common Sqlite_memory);
      ( "SQLite file",
        common Sqlite_file
        @ [ test_case "needs transactions" `Quick (test_sqlite_needs_transactions Sqlite_file);
            test_case "outside a transaction only" `Quick
              (test_statements_outside_a_transaction Sqlite_file) ] );
      ("PostgreSQL", common Postgres @ on_postgresql Postgres);
      ( "PostgreSQL without prepared statements",
        common Postgres_unprepared @ on_postgresql Postgres_unprepared );
    ]
