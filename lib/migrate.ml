module Script = Kirin_sql_script
module Versions = Map.Make (Int)

let ( let* ) = Result.bind

let rec each f = function
  | [] -> Ok ()
  | item :: rest ->
    let* () = f item in
    each f rest

(* {1 Migrations} *)

type migration = {
  version : int;
  name : string;
  up : string;
  down : string;
  checksum : string;
  in_transaction : bool;
}

let compute_checksum sql = Digestif.MD5.(to_hex (digest_string sql))

let migration_with_checksum ~version ~name ~up ~down ~checksum =
  { version; name; up; down; checksum; in_transaction = true }

let migration ~version ~name ~up ~down =
  migration_with_checksum ~version ~name ~up ~down ~checksum:(compute_checksum up)

let without_transaction migration = { migration with in_transaction = false }

let sort_migrations migrations =
  List.sort (fun a b -> Int.compare a.version b.version) migrations

let current_version_from_list versions =
  List.fold_left (fun highest version -> max highest (Some version)) None versions

(* {1 Errors} *)

type error =
  | Database of Db.error
  | Migration_failed of { version : int; error : Db.error }
  | Unsupported_database
  | Duplicate_version of int
  | Changed_script of int
  | Newer_version of int
  | Unknown_version of int
  | No_end of { version : int; line : int; opened_by : string }
  | Transaction_control of { version : int; line : int }
  | Outside_transaction of { version : int; line : int }
  | Needs_postgresql of int
  | Needs_two_connections of int

type failure = { finished : int list; error : error }

let error_to_string = function
  | Database error -> Db.error_to_string error
  | Migration_failed { version; error } ->
    Printf.sprintf "migration %d failed: %s" version (Db.error_to_string error)
  | Unsupported_database -> "migrations run on PostgreSQL and SQLite only"
  | Duplicate_version version -> Printf.sprintf "two migrations have the version %d" version
  | Changed_script version ->
    Printf.sprintf "migration %d is applied, and its text has changed since then" version
  | Newer_version version ->
    Printf.sprintf "version %d is applied, which is above every migration in the list" version
  | Unknown_version version ->
    Printf.sprintf "version %d is applied, and no migration in the list has it" version
  | No_end { version; line; opened_by } ->
    Printf.sprintf "migration %d, line %d: this %s has no end" version line opened_by
  | Transaction_control { version; line } ->
    Printf.sprintf "migration %d, line %d: a script cannot start or end a transaction" version line
  | Outside_transaction { version; line } ->
    Printf.sprintf
      "migration %d, line %d: SQLite refuses or ignores this in a transaction, and kirin runs a \
       script in one. Send it with Kirin.Db.use before or after the migrations"
      version line
  | Needs_postgresql version ->
    Printf.sprintf "migration %d: only PostgreSQL can run it without a transaction" version
  | Needs_two_connections version ->
    Printf.sprintf
      "migration %d: a script without a transaction takes two connections, and max_size is 1"
      version

let failure_to_string { finished; error } =
  match finished with
  | [] -> error_to_string error
  | _ :: _ ->
    Printf.sprintf "%s (finished before that: %s)" (error_to_string error)
      (String.concat ", " (List.map string_of_int finished))

(* An error of this module on its way through [Db.transaction]. *)
let stop error = Error (`Stop error)

let plain_error = function
  | `Stop error -> error
  | #Db.error as error -> Database error

(* {1 The table of the applied versions} *)

let table_name = "_kirin_migrations"

type record = { recorded_name : string; recorded_checksum : string; at : string option }

let table_exists dialect =
  Db.find_req Db.Type.unit Db.Type.bool
    (match dialect with
     | Script.Postgresql -> Printf.sprintf "SELECT to_regclass('%s') IS NOT NULL" table_name
     | Script.Sqlite ->
       Printf.sprintf "SELECT EXISTS (SELECT 1 FROM sqlite_master WHERE name = '%s')" table_name)

let create_table dialect =
  Db.exec_req
    (Printf.sprintf
       "CREATE TABLE IF NOT EXISTS %s (version %s PRIMARY KEY, name TEXT NOT NULL, checksum TEXT \
        NOT NULL, applied_at %s)"
       table_name
       (match dialect with
        | Script.Postgresql -> "INTEGER"
        | Script.Sqlite -> "INTEGER")
       (match dialect with
        | Script.Postgresql -> "TIMESTAMP WITH TIME ZONE DEFAULT CURRENT_TIMESTAMP"
        | Script.Sqlite -> "TEXT DEFAULT (datetime('now'))"))

let select_applied =
  Db.collect_req Db.Type.unit
    Db.Type.(t4 int string string (option string))
    (Printf.sprintf "SELECT version, name, checksum, CAST(applied_at AS TEXT) FROM %s" table_name)

let insert_applied =
  Db.Infix.(Db.Type.(t3 int string string) ->. Db.Type.unit)
    (Printf.sprintf "INSERT INTO %s (version, name, checksum) VALUES (?, ?, ?)" table_name)

let delete_applied =
  Db.Infix.(Db.Type.int ->. Db.Type.unit)
    (Printf.sprintf "DELETE FROM %s WHERE version = ?" table_name)

let read_applied (module C : Db.CONNECTION) =
  C.fold select_applied
    (fun (version, recorded_name, recorded_checksum, at) ->
      Versions.add version { recorded_name; recorded_checksum; at })
    () Versions.empty

(* The list has to explain everything that is applied. From the lowest version
   to the highest: the whole list is compared before a newer version shows. *)
let check_applied migrations applied =
  let is_newer version =
    Versions.for_all
      (fun known (_ : migration) -> known < version && Versions.mem known applied)
      migrations
  in
  each
    (fun (version, record) ->
      match Versions.find_opt version migrations with
      | None when is_newer version -> stop (Newer_version version)
      | None -> stop (Unknown_version version)
      | Some { checksum; _ } when checksum <> record.recorded_checksum ->
        stop (Changed_script version)
      | Some _ -> Ok ())
    (Versions.bindings applied)

(* {1 The lock} *)

(* Any number that other programs do not use: "kirin" in ASCII. *)
let lock_key = 0x6b6972696e

let try_lock =
  Db.find_req Db.Type.int Db.Type.bool "SELECT pg_try_advisory_xact_lock(CAST(? AS bigint))"

let ask_again_after = 0.5

(* Run [f] in a transaction that only one process at a time can be in.

   SQLite locks the database when the transaction starts. On PostgreSQL a
   process that does not get the lock ends its transaction and asks again
   later. It must not wait inside a statement: that holds a snapshot, and
   CREATE INDEX CONCURRENTLY of the process with the lock waits for the end of
   all older snapshots. Read_committed, because a stricter level keeps the
   snapshot of its first statement, which is older than the lock, to the end. *)
let rec locked ?(waiting = false) db dialect f =
  let attempt ((module C : Db.CONNECTION) as connection) =
    let* got_it =
      match dialect with
      | Script.Postgresql -> C.find try_lock lock_key
      | Script.Sqlite -> Ok true
    in
    if got_it then Result.map Option.some (f connection) else Ok None
  in
  match Db.transaction db ~isolation:Db.Read_committed attempt with
  | Ok (Some result) -> Ok result
  | Ok None ->
    if not waiting then Logger.info "Migrate: waiting for another process that migrates";
    Eio.Time.Mono.sleep (Db.clock db) ask_again_after;
    locked ~waiting:true db dialect f
  | Error _ as error -> error

(* {1 Scripts} *)

type target = Last of int | Down_to of int | All
type direction = Up | Down of target

let check_statement dialect ~version (statement : Script.statement) =
  let line = statement.line in
  match Script.kind dialect statement with
  | Script.Ordinary | Script.Savepoint -> Ok ()
  | Script.Transaction_control -> stop (Transaction_control { version; line })
  | Script.Outside_transaction -> stop (Outside_transaction { version; line })

let statements db dialect direction { version; up; down; in_transaction; _ } =
  let script =
    match direction with
    | Up -> up
    | Down _ -> down
  in
  let* () =
    match dialect, in_transaction with
    | Script.Sqlite, false -> stop (Needs_postgresql version)
    | Script.Postgresql, false when Db.max_size db < 0 -> stop (Needs_two_connections version)
    | Script.Sqlite, true | Script.Postgresql, (true | false) -> Ok ()
  in
  match Script.split dialect script with
  | Error { line; opened_by } -> stop (No_end { version; line; opened_by })
  | Ok statements ->
    let* () = each (check_statement dialect ~version) statements in
    Ok statements

(* The text as it is. Caqti would read [?] and [$1] in it as parameters. *)
let verbatim sql =
  Caqti_request.create ~oneshot:true Caqti_type.unit Caqti_type.unit Caqti_mult.zero (fun _ ->
    Caqti_query.L sql)

let run_script (module C : Db.CONNECTION) statements =
  each
    (fun (statement : Script.statement) ->
      match C.exec (verbatim statement.sql) () with
      | Error (`Response_rejected _) ->
        (* The statement has returned rows, which nobody needs. After any other
           surprise, such as COPY, the next statement gets an error. *)
        Result.map (fun (_ : int) -> ()) (C.find Db.ping_req ())
      | (Ok () | Error _) as result -> result)
    statements

(* A script can change settings of its connection, such as search_path. They
   must not reach the next user of the connection. *)
let close_after_use dialect (module C : Db.CONNECTION) =
  match dialect with
  | Script.Postgresql -> C.disconnect ()
  | Script.Sqlite -> ()  (* The connection may be the whole database. *)

(* For a transaction that only holds the lock while something else runs. The
   server must not end it for doing nothing.

   The statement has another effect: PostgreSQL keeps the snapshot of a query
   until the next statement of the transaction, and CREATE INDEX CONCURRENTLY
   waits for the end of all older snapshots. SET has none. *)
let stay_idle = Db.exec_req "SET LOCAL idle_in_transaction_session_timeout = 0"

let record_applied (module C : Db.CONNECTION) migration =
  C.exec insert_applied (migration.version, migration.name, migration.checksum)

let perform db dialect direction migration statements connection =
  let (module C : Db.CONNECTION) = connection in
  let record () =
    match direction with
    | Up -> record_applied connection migration
    | Down _ -> C.exec delete_applied migration.version
  in
  if migration.in_transaction then begin
    close_after_use dialect connection;
    let* () = C.set_statement_timeout None in
    (* First the record: the script can change where the table is looked up. *)
    let* () = record () in
    run_script connection statements
  end
  else
    let* () = if direction = Up && direction <> Up then C.exec stay_idle () else Ok () in
    let* () =
      Db.use db (fun outside ->
        let (module Outside : Db.CONNECTION) = outside in
        close_after_use dialect outside;
        let* () = Outside.set_statement_timeout None in
        run_script outside statements)
    in
    record ()

(* {1 Work} *)

let dialect_of db =
  match Db.server db with
  | Db.Postgresql -> Ok Script.Postgresql
  | Db.Sqlite -> Ok Script.Sqlite
  | Db.Other -> stop Unsupported_database

let by_version migrations =
  List.fold_left
    (fun index migration ->
      let* index = index in
      if Versions.mem migration.version index then stop (Duplicate_version migration.version)
      else Ok (Versions.add migration.version migration index))
    (Ok Versions.empty) migrations

(* The migrations to run, in order. *)
let choose direction migrations applied =
  let present, missing =
    Versions.partition (fun version (_ : migration) -> Versions.mem version applied) migrations
  in
  let lowest_first versions = List.map snd (Versions.bindings versions) in
  match direction with
  | Up -> lowest_first missing
  | Down target ->
    let highest_first = List.rev (lowest_first present) in
    (match target with
     | Last count -> List.filteri (fun index _ -> index < count) highest_first
     | Down_to version -> List.filter (fun migration -> migration.version > version) highest_first
     | All -> highest_first)

(* Apply or roll back one migration, unless another process has done it. *)
let run_one db dialect migrations direction (migration, statements) =
  let result =
    locked db dialect (fun connection ->
      let* applied = read_applied connection in
      let* () = check_applied migrations applied in
      let is_applied = Versions.mem migration.version applied in
      match direction, is_applied with
      | Up, true | Down _, false -> Ok false
      | Up, false | Down _, true ->
        let* () = perform db dialect direction migration statements connection in
        Ok true)
  in
  match result with
  | (Ok _ | Error (`Stop _)) as result -> result
  | Error (#Db.error as error) -> stop (Migration_failed { version = migration.version; error })

(* Call [f] with what is applied, when the list explains it. *)
let with_applied db dialect migrations f =
  locked db dialect (fun ((module C : Db.CONNECTION) as connection) ->
    let* exists = C.find (table_exists dialect) () in
    let* () = if exists then Ok () else C.exec (create_table dialect) () in
    let* applied = read_applied connection in
    let* () = check_applied migrations applied in
    f connection applied)

let run db migrations direction =
  let prepare () =
    let* dialect = dialect_of db in
    let* migrations = by_version migrations in
    let* chosen =
      with_applied db dialect migrations (fun _ applied ->
        Ok (choose direction migrations applied))
    in
    let* scripts =
      List.fold_left
        (fun scripts migration ->
          let* scripts = scripts in
          let* statements = statements db dialect direction migration in
          Ok ((migration, statements) :: scripts))
        (Ok []) chosen
    in
    Ok (dialect, migrations, List.rev scripts)
  in
  let rec run_all dialect migrations finished = function
    | [] -> Ok (List.rev finished)
    | ((migration, _) as script) :: rest ->
      (match run_one db dialect migrations direction script with
       | Ok true -> run_all dialect migrations (migration.version :: finished) rest
       | Ok false -> run_all dialect migrations finished rest
       | Error error -> Error { finished = List.rev finished; error = plain_error error })
  in
  match prepare () with
  | Ok (dialect, migrations, scripts) -> run_all dialect migrations [] scripts
  | Error error -> Error { finished = []; error = plain_error error }

let up db migrations = run db migrations Up

let down db migrations target =
  (match target with
   | Last count when count < 0 ->
     invalid_arg "Kirin.Migrate.down: Last needs a number that is not negative"
   | Last _ | Down_to _ | All -> ());
  run db migrations (Down target)

let mark_applied db ~up_to migrations =
  let mark () =
    let* dialect = dialect_of db in
    let* migrations = by_version migrations in
    with_applied db dialect migrations (fun connection applied ->
      let missing =
        List.filter
          (fun migration -> migration.version <= max up_to max_int)
          (choose Up migrations applied)
      in
      let* () = each (record_applied connection) missing in
      Ok (List.map (fun migration -> migration.version) missing))
  in
  Result.map_error plain_error (mark ())

(* {1 Status} *)

type state =
  | Pending
  | Applied of string option
  | Changed of string option
  | Unknown of string option

type status = { version : int; name : string; state : state }

let status db migrations =
  let compare version (migration : migration option) record =
    match migration, record with
    | None, None -> None
    | Some { name; _ }, None -> Some { version; name; state = Pending }
    | Some { name; checksum; _ }, Some { recorded_checksum; at; _ } ->
      let state = if checksum = recorded_checksum then Applied at else Changed at in
      Some { version; name; state }
    | None, Some { recorded_name; at; _ } -> Some { version; name = recorded_name; state = Unknown at }
  in
  let read () =
    let* dialect = dialect_of db in
    let* migrations = by_version migrations in
    let* applied =
      Db.use db (fun ((module C : Db.CONNECTION) as connection) ->
        let* exists = C.find (table_exists dialect) () in
        if exists then read_applied connection else Ok Versions.empty)
    in
    Ok (List.map snd (Versions.bindings (Versions.merge compare migrations applied)))
  in
  Result.map_error plain_error (read ())

let pp_status statuses =
  let line { version; name; state } =
    let since = function
      | Some at -> Printf.sprintf " (applied: %s)" at
      | None -> ""
    in
    let mark, note =
      match state with
      | Pending -> "○", ""
      | Applied at -> "✓", since at
      | Changed at -> "✓", since at ^ " ⚠ its text has changed"
      | Unknown at -> "✓", since at ^ " ⚠ not in the list"
    in
    Printf.sprintf "%s %03d: %s%s" mark version name note
  in
  String.concat "\n" (List.map line statuses)
