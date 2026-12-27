module Store = Kirin_auth.Session_store

(* How many entries that have expired a new one removes. The statement has to end
   before its timeout, also after a year in which nobody did this. *)
let removed_by_insert = 1000

(* Two servers can do this at the same time. Without SKIP LOCKED each could wait
   for rows that the other one holds. *)
let remove_expired server =
  let locking =
    match (server : Db.server) with
    | Postgresql -> " FOR UPDATE SKIP LOCKED"
    | Sqlite | Other -> ""
  in
  Db.Infix.(Db.Type.int ->. Db.Type.unit)
    (Printf.sprintf
       "DELETE FROM kirin_sessions WHERE id IN \
        (SELECT id FROM kirin_sessions WHERE expires_at <= ? LIMIT %d%s)"
       removed_by_insert locking)

let entry =
  Db.Type.(
    product (fun value version expires_at -> { Store.value; version; expires_at })
    @@ proj string (fun entry -> entry.Store.value)
    @@ proj int (fun entry -> entry.Store.version)
    @@ proj int (fun entry -> entry.Store.expires_at)
    @@ proj_end)

let select =
  Db.find_opt_req Db.Type.string entry
    "SELECT value, version, expires_at FROM kirin_sessions WHERE id = ?"

let insert =
  Db.Infix.(Db.Type.(t2 string entry) ->. Db.Type.unit)
    "INSERT INTO kirin_sessions (id, value, version, expires_at) VALUES (?, ?, ?, ?)"

let update =
  Db.Infix.(Db.Type.(t3 entry string int) ->. Db.Type.unit)
    "UPDATE kirin_sessions SET value = ?, version = ?, expires_at = ? WHERE id = ? AND version = ?"

let delete =
  Db.Infix.(Db.Type.string ->. Db.Type.unit) "DELETE FROM kirin_sessions WHERE id = ?"

let create db =
  let remove_expired = remove_expired (Db.server db) in
  let use f = Result.map_error Db.error_to_string (Db.use db f) in
  let replace key ~version entry =
    match
      Db.use db (fun (module C) -> C.exec_with_affected_count update (entry, key, version))
    with
    | Ok changed -> Ok (changed > 0)
    | Error `Unsupported -> Error "the database driver does not count changed rows"
    | Error (#Db.error as error) -> Error (Db.error_to_string error)
  in
  {
    Store.find = (fun key -> use (fun (module C) -> C.find_opt select key));
    add =
      (fun ~now key entry ->
        use (fun (module C) ->
          Result.bind (C.exec remove_expired now) (fun () -> C.exec insert (key, entry))));
    replace;
    remove = (fun key -> use (fun (module C) -> C.exec delete key));
  }

(* Every application that has run it keeps a checksum of this text, so not even a
   space in it can change. *)
let up =
  {|CREATE TABLE kirin_sessions (
  id TEXT PRIMARY KEY,
  value TEXT NOT NULL,
  version BIGINT NOT NULL,
  expires_at BIGINT NOT NULL
);
CREATE INDEX kirin_sessions_by_expiry ON kirin_sessions (expires_at);
|}

let migration ~version =
  Migrate.migration ~version ~name:"kirin_sessions" ~up ~down:"DROP TABLE kirin_sessions"
