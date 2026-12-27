(** A database in several processes, such as the workers of [Kirin.Cluster]. This is
    a program of its own, because OCaml cannot fork a process that has started a
    domain. *)

open Alcotest
open Db_support
module Migrate = Kirin_db.Migrate

let migrations =
  [ Migrate.migration ~version:1 ~name:"create_users" ~up:"CREATE TABLE users (id INTEGER)"
      ~down:"DROP TABLE users" ]

let migrate uri =
  in_event_loop @@ fun _ env ->
  Eio.Switch.run @@ fun sw ->
  let db = ok (Db.connect ~sw ~env uri) in
  match Migrate.up db migrations with
  | Ok versions -> List.length versions
  | Error failure -> fail (Migrate.failure_to_string failure)

let fork work =
  match Unix.fork () with
  | 0 ->
    Unix._exit
      (match work () with
       | () -> 0
       | exception exn -> prerr_endline (Printexc.to_string exn); 1)
  | pid -> pid

(* The workers start together. Each writes how many migrations it has made. *)
let test_workers backend () =
  with_uri backend @@ fun uri ->
  let from_workers, to_parent = Unix.pipe ~cloexec:true () in
  let work () =
    let made = string_of_int (migrate uri) in
    ignore (Unix.write_substring to_parent made 0 (String.length made) : int)
  in
  let workers = List.init 3 (fun _ -> fork work) in
  Unix.close to_parent;
  let succeeded pid = snd (Unix.waitpid [] pid) = Unix.WEXITED 0 in
  check (list bool) "every worker has connected" [ true; true; true ] (List.map succeeded workers);
  let made = In_channel.input_all (Unix.in_channel_of_descr from_workers) in
  Unix.close from_workers;
  check (list char) "one of them has migrated" [ '0'; '0'; '1' ]
    (List.sort Char.compare (List.of_seq (String.to_seq made)))

let () =
  run "Db in a cluster"
    [
      ( "workers",
        [
          test_case "SQLite file" `Quick (test_workers Sqlite_file);
          test_case "PostgreSQL" `Quick (test_workers Postgres);
        ] );
    ]
