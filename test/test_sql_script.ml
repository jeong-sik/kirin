(** Reading SQL: the statements of a script, and what they do to a transaction. *)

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

(* Files with the line ends of Windows, and of a Mac before 2001. SQLite ends a
   comment at a line feed only. *)
let test_line_ends () =
  on_both "-- a;\r\nSELECT 1;\r\nSELECT 2;\r\n" [ "SELECT 1"; "SELECT 2" ];
  splits Postgresql "-- a;\rSELECT 1;\rSELECT 2;\r" [ "SELECT 1"; "SELECT 2" ] ();
  splits Sqlite "-- a;\rSELECT 1;\nSELECT 2" [ "SELECT 2" ] ()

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
  let body = {|BEGIN ATOMIC SELECT CASE WHEN true THEN 1 END AS "end"; SELECT 2; END|} in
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

let show_kind = function
  | Script.Ordinary -> "ordinary"
  | Script.Transaction_control -> "transaction control"
  | Script.Savepoint -> "savepoint"
  | Script.Outside_transaction -> "outside of a transaction"

let show_request = function
  | Script.One kind -> show_kind kind
  | Script.Several -> "several statements"

let request = testable (Fmt.of_to_string show_request) ( = )

let test_kinds () =
  let all dialects expected =
    List.iter (fun sql ->
      List.iter
        (fun dialect ->
          (* A semicolon at the end changes how it is read. *)
          List.iter
            (fun sql -> check request sql (Script.One expected) (Script.request dialect sql))
            [ sql; sql ^ ";"; "/* a; */ " ^ sql ^ " -- b" ])
        dialects)
  in
  let both = [ Script.Postgresql; Script.Sqlite ] in
  all both Script.Transaction_control
    [ "BEGIN"; "begin immediate"; "START TRANSACTION"; "COMMIT"; "END"; "ROLLBACK"; "ABORT";
      "ROLLBACK WORK"; "PREPARE TRANSACTION 'x'" ];
  all both Script.Savepoint [ "SAVEPOINT a" ];
  all both Script.Ordinary
    [ "RELEASE a"; "ROLLBACK TO a"; "rollback transaction to savepoint a"; "COMMIT PREPARED 'x'";
      "ROLLBACK PREPARED 'x'"; "PREPARE p AS SELECT 1"; "SELECT 1"; "SELECT 'BEGIN'" ];
  all [ Script.Postgresql ] Script.Ordinary [ "DO $$ BEGIN; END $$"; "VACUUM" ];
  all [ Script.Sqlite ] Script.Outside_transaction
    [ "VACUUM"; "vacuum INTO 'copy.db'"; "PRAGMA foreign_keys = OFF"; "PRAGMA foreign_keys(0)";
      "PRAGMA foreign_keys = 'off'"; "pragma main.foreign_keys=on"; "PRAGMA journal_mode = WAL";
      "PRAGMA journal_mode(\"wal\")" ];
  all [ Script.Sqlite ] Script.Ordinary
    [ "PRAGMA foreign_keys"; "PRAGMA main.journal_mode"; "PRAGMA defer_foreign_keys = ON";
      "PRAGMA table_info(foreign_keys)" ]

let test_several () =
  List.iter
    (fun (sql, expected) ->
      List.iter
        (fun dialect -> check request sql expected (Script.request dialect sql))
        [ Script.Postgresql; Script.Sqlite ])
    [ ("SELECT 1; SELECT 2", Script.Several); ("SELECT 1; ; BEGIN;", Script.Several);
      ("", Script.One Script.Ordinary); (";", Script.One Script.Ordinary); ("SELECT ';'", Script.One Script.Ordinary);
      ("SELECT 'a; BEGIN", Script.One Script.Ordinary) ]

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

(* The short way for a text without a semicolon finds the same as the long one. *)
let same_kind name dialect =
  let open QCheck2 in
  let words =
    [ "ROLLBACK"; "work"; "to"; "COMMIT"; "prepared"; "BEGIN"; "SAVEPOINT"; "PRAGMA"; "main";
      "foreign_keys"; "VACUUM"; "x"; "1"; "="; "("; ")"; "'a;b'"; ";"; "-- c;\n"; "/* c; */" ]
  in
  Test.make ~name ~count:2000 ~print:Print.string
    (Gen.map (String.concat " ") Gen.(list_size (0 -- 7) (one_of words)))
    (fun text ->
      Script.request dialect text
      = (match Script.split dialect text with
         | Ok [ statement ] -> Script.One (Script.kind dialect statement)
         | Ok (_ :: _ :: _) -> Script.Several
         | Ok [] | Error _ -> Script.One Script.Ordinary))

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
          case "line ends" test_line_ends;
          case "parentheses" test_parentheses;
          case "quotes of PostgreSQL" test_postgresql_quotes;
          case "functions of PostgreSQL" test_postgresql_functions;
          case "quotes of SQLite" test_sqlite_quotes;
          case "triggers of SQLite" test_sqlite_triggers;
          case "no end" test_no_end;
          case "lines" test_lines;
        ] );
      ("request", [ case "kinds" test_kinds; case "several statements" test_several ]);
      ( "properties",
        List.map QCheck_alcotest.to_alcotest
          [
            round_trip "PostgreSQL gives back the statements" Script.Postgresql (pieces @ of_postgresql);
            round_trip "SQLite gives back the statements" Script.Sqlite (pieces @ of_sqlite);
            same_kind "PostgreSQL, with and without a semicolon" Script.Postgresql;
            same_kind "SQLite, with and without a semicolon" Script.Sqlite;
            total "PostgreSQL never raises" Script.Postgresql;
            total "SQLite never raises" Script.Sqlite;
          ] );
    ]
