(** What needs no database, in a program that links no driver. test_db_connect.ml and
    test_migrate.ml have the rest. *)

open Alcotest

module Mig = Kirin_db.Migrate

let test_migrate_create () =
  let m = Mig.migration ~version:1 ~name:"create_users"
    ~up:"CREATE TABLE users (id INT PRIMARY KEY)"
    ~down:"DROP TABLE users" in
  check int "version" 1 m.version;
  check string "name" "create_users" m.name;
  check string "up" "CREATE TABLE users (id INT PRIMARY KEY)" m.up;
  check string "down" "DROP TABLE users" m.down;
  (* checksum should be computed from up SQL *)
  check bool "checksum not empty" true (String.length m.checksum > 0)

let test_migrate_checksum () =
  let m1 = Mig.migration ~version:1 ~name:"test" ~up:"SELECT 1" ~down:"SELECT 2" in
  let m2 = Mig.migration ~version:2 ~name:"test" ~up:"SELECT 1" ~down:"SELECT 3" in
  let m3 = Mig.migration ~version:3 ~name:"test" ~up:"SELECT 2" ~down:"SELECT 1" in
  (* Same up SQL should produce same checksum *)
  check string "same checksum" m1.checksum m2.checksum;
  (* Different up SQL should produce different checksum *)
  check bool "different checksum" true (m1.checksum <> m3.checksum)

let test_migrate_sort () =
  let migrations = Mig.[
    migration ~version:3 ~name:"c" ~up:"" ~down:"";
    migration ~version:1 ~name:"a" ~up:"" ~down:"";
    migration ~version:2 ~name:"b" ~up:"" ~down:"";
  ] in
  let sorted = Mig.sort_migrations migrations in
  check int "first version" 1 (List.nth sorted 0).version;
  check int "second version" 2 (List.nth sorted 1).version;
  check int "third version" 3 (List.nth sorted 2).version

let test_migrate_current_version () =
  check (option int) "empty list" None (Mig.current_version_from_list []);
  check (option int) "single" (Some 5) (Mig.current_version_from_list [5]);
  check (option int) "multiple" (Some 10) (Mig.current_version_from_list [5; 10; 3; 7])

let migrate_tests = [
  test_case "create migration" `Quick test_migrate_create;
  test_case "checksum" `Quick test_migrate_checksum;
  test_case "sort migrations" `Quick test_migrate_sort;
  test_case "current version" `Quick test_migrate_current_version;
]

module D = Kirin_db

let test_db_missing_driver () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let expect_hint uri library =
    match D.connect ~sw ~env uri with
    | Error (`Load_failed _ as error) ->
      let text = D.error_to_string error in
      let hint = "add " ^ library ^ " to the libraries" in
      check bool (Printf.sprintf "%S contains %S" text hint) true
        (Test_helpers.string_contains text hint)
    | Error error -> fail (D.error_to_string error)
    | Ok _ -> fail "connected without a driver"
  in
  expect_hint "postgresql://localhost/shop" "caqti-driver-postgresql";
  expect_hint "sqlite3::memory:" "caqti-driver-sqlite3"

let () =
  run "Kirin_db without a driver"
    [
      ("migrations", migrate_tests);
      ("connect", [ test_case "missing driver" `Quick test_db_missing_driver ]);
    ]
