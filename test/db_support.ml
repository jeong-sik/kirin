(** Databases for the tests of [Kirin.Db] and [Kirin.Migrate].

    SQLite runs everywhere. PostgreSQL runs when [KIRIN_TEST_POSTGRES] holds the
    URI of a database that the tests may write to; without it those tests are
    skipped. If the variable is set and the server does not answer, they
    fail. *)

module Db = Kirin.Db

let ( let* ) = Result.bind

type backend =
  | Sqlite_memory
  | Sqlite_file
  | Postgres
  | Postgres_unprepared  (* with [prepared_statements = false] *)

let config_for backend config =
  match backend with
  | Sqlite_memory | Sqlite_file | Postgres -> config
  | Postgres_unprepared -> { config with Db.prepared_statements = false }

let postgres_variable = "KIRIN_TEST_POSTGRES"

(* A test that takes longer hangs. *)
let stall_limit = 120.0

let ok = function
  | Ok value -> value
  | Error error -> Alcotest.fail (Db.error_to_string error)

(* The environment with a clock that the test moves. *)
let with_clock clock (env : Caqti_eio.stdenv) : Caqti_eio.stdenv =
  object
    method net = env#net
    method clock = (clock :> float Eio.Time.clock_ty Eio.Resource.t)
    method mono_clock = env#mono_clock
  end

let with_uri backend f =
  match backend with
  | Sqlite_memory -> f "sqlite3::memory:"
  | Sqlite_file ->
    let path = Filename.temp_file "kirin_test" ".db" in
    Fun.protect
      ~finally:(fun () ->
        List.iter
          (fun suffix ->
            let file = path ^ suffix in
            if Sys.file_exists file then Sys.remove file)
          [ ""; "-journal"; "-wal"; "-shm" ])
      (fun () -> f ("sqlite3:" ^ path))
  | Postgres | Postgres_unprepared ->
    (match Sys.getenv_opt postgres_variable with
     | Some uri -> f uri
     | None -> Alcotest.skip ())

(* Run [f] in an event loop, with the environment that [Db.connect] takes. *)
let in_event_loop f =
  Eio_main.run @@ fun env ->
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) stall_limit @@ fun () ->
  f env (env :> Caqti_eio.stdenv)

let yield () = for _ = 1 to 20 do Eio.Fiber.yield () done

(* {1 Statements} *)

let command = Db.exec_req
let text_rows sql = Db.collect_req Caqti_type.unit Caqti_type.string sql
let one_text sql = Db.find_req Caqti_type.unit Caqti_type.string sql
let one_int sql = Db.find_req Caqti_type.unit Caqti_type.int sql

let run_command db sql = Db.use db (fun (module C) -> C.exec (command sql) ())

(* {1 The server side of PostgreSQL} *)

(* The number of the server process that serves this connection. *)
let backend_pid = one_int "SELECT pg_backend_pid()"

(* What a restart of the server does to a session, for one session. *)
let terminate =
  Db.find_req Caqti_type.int Caqti_type.bool "SELECT pg_terminate_backend(CAST(? AS int))"

let session_exists =
  Db.find_req Caqti_type.int Caqti_type.int
    "SELECT count(*) FROM pg_stat_activity WHERE pid = CAST(? AS int)"

let sessions_named =
  Db.find_req Caqti_type.string Caqti_type.int
    "SELECT count(*) FROM pg_stat_activity WHERE application_name = ?"

(* Wait until the server says so. It ends a session shortly after it was told. *)
let rec wait_until condition = if not (condition ()) then (Eio.Fiber.yield (); wait_until condition)
