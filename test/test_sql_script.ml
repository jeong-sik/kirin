(** Splitting a migration script into statements. *)

open Alcotest
module Script = Kirin_sql_script

let sql (statements : Script.statement list) = List.map (fun s -> s.Script.sql) statements

let split dialect script =
  match Script.split dialect script with
  | Ok statements -> statements
  | Error { line; opened_by } -> failf "line %d: %s has no end" line opened_by

let splits dialect script expected () =
  check (list string) script expected (sql (split dialect script))

let on_both script expected =
  List.iter (fun dialect -> splits dialect script expected ()) [ Script.Postgresql; Script.Sqlite ]

let test_plain () =
  on_both "CREATE TABLE a (x int); CREATE TABLE b (y int);\n"
    [ "CREATE TABLE a (x int)"; "CREATE TABLE b (y int)" ];
  on_both "SELECT 1; SELECT 2" [ "SELECT 1"; "SELECT 2" ];
  on_both ";;  ;\nSELECT 1;;" [ "SELECT 1" ];
  on_both "" [];
  on_both " \n\t" []

let test_quotes () =
  on_both "INSERT INTO t VALUES ('a;b'); SELECT 1" [ "INSERT INTO t VALUES ('a;b')"; "SELECT 1" ];
  on_both "SELECT 'it''s; here'; SELECT 1" [ "SELECT 'it''s; here'"; "SELECT 1" ];
  on_both {|SELECT "a;""b" FROM t; SELECT 1|} [ {|SELECT "a;""b" FROM t|}; "SELECT 1" ];
  (* A backslash means nothing in an ordinary string. *)
  on_both {|SELECT 'C:\'; SELECT 1|} [ {|SELECT 'C:\'|}; "SELECT 1" ]

let test_comments () =
  on_both "-- a; b\nSELECT 1; -- c;\nSELECT 2 -- d;" [ "SELECT 1"; "SELECT 2 -- d;" ];
  on_both "/* a; b */ SELECT /* ; */ 1; /* c */" [ "SELECT /* ; */ 1" ];
  on_both "SELECT '--'; SELECT '/*'; SELECT 1" [ "SELECT '--'"; "SELECT '/*'"; "SELECT 1" ];
  on_both "-- it's\nSELECT 1" [ "SELECT 1" ];
  splits Postgresql "/* a /* b */ ; */ SELECT 1" [ "SELECT 1" ] ();
  splits Sqlite "/* a /* b */ SELECT 1; SELECT 2" [ "SELECT 1"; "SELECT 2" ] ()

let test_parentheses () =
  on_both "CREATE RULE r AS ON INSERT TO t DO ALSO (SELECT 1; SELECT 2); SELECT 3"
    [ "CREATE RULE r AS ON INSERT TO t DO ALSO (SELECT 1; SELECT 2)"; "SELECT 3" ]

let test_postgresql_quotes () =
  let splits = splits Postgresql in
  splits {|SELECT E'it\'s; here'; SELECT 1|} [ {|SELECT E'it\'s; here'|}; "SELECT 1" ] ();
  splits {|SELECT e'\\'; SELECT 1|} [ {|SELECT e'\\'|}; "SELECT 1" ] ();
  splits {|SELECT E'two '' quotes \'; here'; SELECT 1|}
    [ {|SELECT E'two '' quotes \'; here'|}; "SELECT 1" ] ();
  (* The E belongs to a name here. *)
  splits {|SELECT date'\'; SELECT 1|} [ {|SELECT date'\'|}; "SELECT 1" ] ();
  splits "DO $$ BEGIN; END $$; SELECT 1" [ "DO $$ BEGIN; END $$"; "SELECT 1" ] ();
  splits "SELECT $a$ $b$; $$; $a$; SELECT 1" [ "SELECT $a$ $b$; $$; $a$"; "SELECT 1" ] ();
  splits "SELECT $größe$;$größe$; SELECT 1" [ "SELECT $größe$;$größe$"; "SELECT 1" ] ();
  splits "PREPARE p AS SELECT $1; EXECUTE p($$;$$)" [ "PREPARE p AS SELECT $1"; "EXECUTE p($$;$$)" ] ();
  splits "SELECT a$b$ FROM t; SELECT c$b$ FROM t" [ "SELECT a$b$ FROM t"; "SELECT c$b$ FROM t" ] ();
  splits "SELECT x[1]; SELECT 1" [ "SELECT x[1]"; "SELECT 1" ] ()

let test_postgresql_functions () =
  let body = "BEGIN ATOMIC SELECT CASE WHEN true THEN 1 END; SELECT 2; END" in
  let create = "CREATE FUNCTION f() RETURNS int " ^ body in
  splits Postgresql (create ^ "; SELECT 1") [ create; "SELECT 1" ] ();
  let replace = "create or replace procedure p() " ^ body in
  splits Postgresql (replace ^ "; SELECT 1") [ replace; "SELECT 1" ] ();
  splits Postgresql "BEGIN; SELECT CASE WHEN true THEN 1 END; END; SELECT 1"
    [ "BEGIN"; "SELECT CASE WHEN true THEN 1 END"; "END"; "SELECT 1" ] ();
  splits Postgresql "CREATE TRIGGER t AFTER INSERT ON a EXECUTE FUNCTION f(); SELECT 1"
    [ "CREATE TRIGGER t AFTER INSERT ON a EXECUTE FUNCTION f()"; "SELECT 1" ] ()

let test_sqlite_quotes () =
  let splits = splits Sqlite in
  splits "SELECT `a;``b`; SELECT 1" [ "SELECT `a;``b`"; "SELECT 1" ] ();
  splits "SELECT [a;'b]; SELECT 1" [ "SELECT [a;'b]"; "SELECT 1" ] ();
  splits "SELECT $a; SELECT $b" [ "SELECT $a"; "SELECT $b" ] ()

let test_sqlite_triggers () =
  let body = "AFTER INSERT ON a BEGIN SELECT CASE WHEN 1 THEN 2 END; DELETE FROM b; END" in
  List.iter
    (fun create ->
      let trigger = create ^ " t " ^ body in
      splits Sqlite (trigger ^ "; SELECT 1;") [ trigger; "SELECT 1" ] ();
      splits Sqlite trigger [ trigger ] ();
      let commented = trigger ^ " -- done\n" in
      splits Sqlite (commented ^ "; SELECT 1") [ String.trim commented; "SELECT 1" ] ())
    [ "CREATE TRIGGER"; "CREATE TEMP TRIGGER"; "create temporary trigger" ]

let test_no_end () =
  let refused dialect script line opened_by =
    match Script.split dialect script with
    | Ok statements -> failf "%S gave %d statements" script (List.length statements)
    | Error error -> check (pair int string) script (line, opened_by) (error.line, error.opened_by)
  in
  refused Postgresql "SELECT 1;\nSELECT 'a" 2 "'";
  refused Postgresql {|SELECT E'a\'|} 1 "E'";
  refused Postgresql {|SELECT E'a\|} 1 "E'";
  refused Postgresql "\n\nDO $body$ $$ $bod$" 3 "$body$";
  refused Postgresql "SELECT 1 /* /* */" 1 "/*";
  refused Sqlite "SELECT \"a" 1 "\"";
  refused Sqlite "SELECT `a" 1 "`";
  refused Sqlite "SELECT [a" 1 "[";
  refused Sqlite "SELECT 1; /* a" 1 "/*"

let test_lines () =
  let statements = split Postgresql "SELECT 1;\n-- x\nSELECT\n 2; SELECT 3" in
  check (list int) "where each statement starts" [ 1; 3; 4 ]
    (List.map (fun (statement : Script.statement) -> statement.line) statements)

let test_transaction_control () =
  let controls script =
    match split Postgresql script with
    | [ statement ] -> Script.controls_transaction statement
    | statements -> failf "%S gave %d statements" script (List.length statements)
  in
  let all expected = List.iter (fun script -> check bool script expected (controls script)) in
  all true
    [ "BEGIN"; "begin immediate"; "START TRANSACTION"; "COMMIT"; "END"; "ROLLBACK"; "ABORT";
      "ROLLBACK WORK"; "PREPARE TRANSACTION 'x'" ];
  all false
    [ "SAVEPOINT a"; "RELEASE a"; "ROLLBACK TO a"; "rollback transaction to savepoint a";
      "PREPARE p AS SELECT 1"; "SELECT 1"; "DO $$ BEGIN END $$" ]

(* {1 Any list of statements comes back from its script} *)

let pieces =
  [ "SELECT"; "x"; "1"; "$1"; "'a;b'"; "'it''s'"; "\"a;b\""; "/* ; */"; "(a; b)"; ","; "=";
    "end"; "begin"; "case" ]

let of_postgresql = [ "$$;$$"; "$t$ ; $$ $t$"; "E'\\';'"; "/* /* */ ; */" ]
let of_sqlite = [ "`a;b`"; "[a;b]" ]

let one_of items = QCheck2.Gen.(map (List.nth items) (int_bound (List.length items - 1)))

let round_trip name dialect pieces =
  let open QCheck2 in
  let statement =
    Gen.map (fun rest -> "SELECT " ^ String.concat " " rest) Gen.(list_size (1 -- 8) (one_of pieces))
  in
  let blank = one_of [ ""; " "; "\n"; "-- c;\n"; "/* c; */" ] in
  Test.make ~name ~count:500 ~print:Print.(list (pair string string))
    Gen.(list_size (0 -- 6) (pair blank statement))
    (fun statements ->
      let script = String.concat ";" (List.map (fun (blank, s) -> blank ^ s) statements) in
      Result.map sql (Script.split dialect script) = Ok (List.map snd statements))

(* Whatever the text is, the answer is a result. *)
let total name dialect =
  let open QCheck2 in
  let char = Gen.map (String.get "aE1$'\"`[];()/*-\\\n ") (Gen.int_bound 17) in
  Test.make ~name ~count:2000 ~print:Print.string (Gen.string_size ~gen:char (Gen.int_range 0 30))
    (fun text -> match Script.split dialect text with Ok _ | Error _ -> true)

let () =
  let case name f = test_case name `Quick f in
  run "Sql_script"
    [
      ( "split",
        [
          case "plain" test_plain;
          case "quotes" test_quotes;
          case "comments" test_comments;
          case "parentheses" test_parentheses;
          case "quotes of PostgreSQL" test_postgresql_quotes;
          case "functions of PostgreSQL" test_postgresql_functions;
          case "quotes of SQLite" test_sqlite_quotes;
          case "triggers of SQLite" test_sqlite_triggers;
          case "no end" test_no_end;
          case "lines" test_lines;
          case "transaction control" test_transaction_control;
        ] );
      ( "properties",
        List.map QCheck_alcotest.to_alcotest
          [
            round_trip "PostgreSQL gives back the statements" Script.Postgresql (pieces @ of_postgresql);
            round_trip "SQLite gives back the statements" Script.Sqlite (pieces @ of_sqlite);
            total "PostgreSQL never raises" Script.Postgresql;
            total "SQLite never raises" Script.Sqlite;
          ] );
    ]
