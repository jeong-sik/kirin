(** Databases for the tests of [Kirin_db] and [Kirin_db.Migrate].

    SQLite runs everywhere. PostgreSQL runs when [KIRIN_TEST_POSTGRES] holds the
    URI of a database that the tests may write to, and PgBouncer when
    [KIRIN_TEST_PGBOUNCER] does. Without the variable those tests are skipped. If
    it is set and the server does not answer, they fail. *)

module Db = Kirin_db

let ( let* ) = Result.bind

type backend =
  | Sqlite_memory
  | Sqlite_file
  | Postgres
  | Postgres_unprepared  (* with [prepared_statements = false] *)
  | Pgbouncer  (* the same through PgBouncer, with [pool_mode = transaction] *)

let is_postgres = function
  | Postgres | Postgres_unprepared | Pgbouncer -> true
  | Sqlite_memory | Sqlite_file -> false

let config_for backend config =
  match backend with
  | Sqlite_memory | Sqlite_file | Postgres -> config
  | Postgres_unprepared | Pgbouncer -> { config with Db.prepared_statements = false }

(* A test that takes more seconds than this hangs. *)
let stall_limit = 120

let ok = function
  | Ok value -> value
  | Error error -> Alcotest.fail (Db.error_to_string error)

(* What [Db.connect] takes of the environment. *)
type env =
  < clock : float Eio.Time.clock_ty Eio.Resource.t;
    domain_mgr : Eio.Domain_manager.ty Eio.Resource.t;
    mono_clock : Eio.Time.Mono.ty Eio.Resource.t;
    net : [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t >

(* The environment with a clock that the test moves. Such a clock belongs to one
   domain, so the connections are opened there too. *)
let with_clock (clock : Eio_mock.Clock.Mono.t) (env : env) : env =
  object
    method clock = env#clock
    method domain_mgr = Eio_mock.Domain_manager.create ()
    method mono_clock = (clock :> Eio.Time.Mono.ty Eio.Resource.t)
    method net = env#net
  end

let pass clock seconds =
  let span = Option.get (Mtime.Span.of_float_ns (seconds *. 1e9)) in
  Eio_mock.Clock.Mono.set_time clock (Option.get (Mtime.add_span (Eio.Time.Mono.now clock) span))

(* Run [f] with a URI that puts the tables into a schema of their own. Two runs
   of the tests can then share a database. [settings] are run-time parameters.
   [variable] is where [uri] comes from. *)
let with_schema ~variable uri settings f =
  let schema = Printf.sprintf "kirin_test_%d_%.0f" (Unix.getpid ()) (Unix.gettimeofday () *. 1e6) in
  let execute sql =
    match new Postgresql.connection ~conninfo:uri () with
    | connection ->
      Fun.protect
        ~finally:(fun () -> connection#finish)
        (fun () -> ignore (connection#exec ~expect:[ Postgresql.Command_ok ] sql))
    | exception Postgresql.Error error ->
      Alcotest.failf "%s: %s" variable (Postgresql.string_of_error error)
  in
  let options =
    (* "%20-c" separates the settings, and "%3D" is "=". *)
    String.concat ""
      (List.map
         (fun (name, value) -> Printf.sprintf "%%20-c%s%%3D%s" name value)
         (("search_path", schema) :: settings))
  in
  execute ("CREATE SCHEMA " ^ schema);
  Fun.protect
    ~finally:(fun () -> execute ("DROP SCHEMA " ^ schema ^ " CASCADE"))
    (fun () -> f (uri ^ (if String.contains uri '?' then "&" else "?") ^ "options=" ^ options))

let with_uri ?(settings = []) backend f =
  let from variable =
    match Sys.getenv_opt variable with
    | Some uri -> with_schema ~variable uri settings f
    | None -> Alcotest.skip ()
  in
  match backend with
  | Sqlite_memory -> f "sqlite3::memory:"
  | Sqlite_file ->
    (* An [@] is a sign of a wrong address, but not in the path of a file. *)
    let path = Filename.temp_file "kirin@test" ".db" in
    Fun.protect
      ~finally:(fun () ->
        List.iter
          (fun suffix ->
            let file = path ^ suffix in
            if Sys.file_exists file then Sys.remove file)
          [ ""; "-journal"; "-wal"; "-shm" ])
      (fun () -> f ("sqlite3:" ^ path))
  | Postgres | Postgres_unprepared -> from "KIRIN_TEST_POSTGRES"
  | Pgbouncer -> from "KIRIN_TEST_PGBOUNCER"

(* Run [f] in an event loop, with the environment and the part of it for
   [Db.connect]. If it hangs, the alarm ends the program: a cancellation would
   wait for the statement that hangs. *)
let in_event_loop f =
  let alarm seconds = ignore (Unix.alarm seconds : int) in
  alarm stall_limit;
  Fun.protect ~finally:(fun () -> alarm 0) @@ fun () ->
  Eio_main.run @@ fun full_env -> f full_env (full_env :> env)

let yield () = for _ = 1 to 20 do Eio.Fiber.yield () done

let contains text part =
  let length = String.length part in
  let rec from i =
    i + length <= String.length text && (String.sub text i length = part || from (i + 1))
  in
  from 0

(* {1 Statements} *)

let command = Db.exec_req
let text_rows sql = Db.collect_req Caqti_type.unit Caqti_type.string sql
let one_text sql = Db.find_req Caqti_type.unit Caqti_type.string sql
let one_int sql = Db.find_req Caqti_type.unit Caqti_type.int sql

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

(* Where the server of [uri] listens: a name or the folder of a socket, and a port. *)
let host_and_port uri =
  let connection = new Postgresql.connection ~conninfo:uri () in
  Fun.protect
    ~finally:(fun () -> connection#finish)
    (fun () -> (connection#host, connection#port))

(* The database of [uri] on other servers, as libpq writes several of them. *)
let on_hosts uri ~host ~port =
  let uri = List.fold_left Uri.remove_query_param (Uri.of_string uri) [ "host"; "port" ] in
  (* An empty host. Without any, Caqti drops the name of the database. *)
  let uri = Uri.with_port (Uri.with_host uri (Some "")) None in
  Uri.to_string (Uri.add_query_params' uri [ ("host", host); ("port", port) ])

(* Call [f uri cut], where [uri] leads to the server through a relay. [cut ()]
   does what a firewall does that forgets connections: those that are open stay
   open at both ends, but nothing passes any more. Later ones work. The relay has
   a domain of its own, because libpq connects with a blocking call. *)
let with_relay env uri f =
  let net = Eio.Stdenv.net env in
  let server =
    let host, port = host_and_port uri in
    if String.starts_with ~prefix:"/" host then `Unix (Printf.sprintf "%s/.s.PGSQL.%s" host port)
    else List.hd (Eio.Net.getaddrinfo_stream net host ~service:port)
  in
  let folder = Filename.temp_dir "kirin_test" "" in
  let socket = Filename.concat folder ".s.PGSQL.5432" in
  (* Whether the connections that are accepted now still pass data. *)
  let wire = Atomic.make (Atomic.make true) in
  let cut () = Atomic.set (Atomic.exchange wire (Atomic.make true)) false in
  let rec pass intact source target =
    let buffer = Cstruct.create 4096 in
    match Eio.Flow.single_read source buffer with
    | length when Atomic.get intact ->
      Eio.Flow.write target [ Cstruct.sub buffer 0 length ];
      pass intact source target
    | exception End_of_file when Atomic.get intact -> Eio.Flow.shutdown target `Send
    | (_ : int) | exception (End_of_file | Eio.Io _) -> ()
  in
  let is_open, set_open = Eio.Promise.create () in
  let relay () =
    Eio.Switch.run @@ fun sw ->
    let listener = Eio.Net.listen ~sw ~backlog:8 net (`Unix socket) in
    Eio.Promise.resolve set_open ();
    while true do
      let client, _ = Eio.Net.accept ~sw listener in
      let server = Eio.Net.connect ~sw net server and intact = Atomic.get wire in
      Eio.Fiber.fork ~sw (fun () -> pass intact client server);
      Eio.Fiber.fork ~sw (fun () -> pass intact server client)
    done
  in
  Fun.protect
    ~finally:(fun () ->
      if Sys.file_exists socket then Sys.remove socket;
      Sys.rmdir folder)
    (fun () ->
      Eio.Fiber.first
        (fun () -> Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) relay)
        (fun () ->
          Eio.Promise.await is_open;
          f (on_hosts uri ~host:folder ~port:"5432") cut))
