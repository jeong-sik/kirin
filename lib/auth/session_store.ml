type entry = { value : string; version : int; expires_at : int }

type t = {
  find : string -> (entry option, string) result;
  add : now:int -> string -> entry -> (unit, string) result;
  replace : string -> version:int -> entry -> (bool, string) result;
  remove : string -> (unit, string) result;
}

(* {1 In memory} *)

module Entries = Map.Make (String)

(* The keys, the one that expires first in front. *)
module Queue = Set.Make (struct
    type t = int * string

    let compare (time, key) (time', key') =
      match Int.compare time time' with 0 -> String.compare key key' | order -> order
  end)

(* Every entry is in [queue] too. *)
type kept = { entries : entry Entries.t; count : int; queue : Queue.t }

let without key kept =
  match Entries.find_opt key kept.entries with
  | None -> kept
  | Some { expires_at; _ } ->
    {
      entries = Entries.remove key kept.entries;
      count = kept.count - 1;
      queue = Queue.remove (expires_at, key) kept.queue;
    }

let with_entry key entry kept =
  let kept = without key kept in
  {
    entries = Entries.add key entry kept.entries;
    count = kept.count + 1;
    queue = Queue.add (entry.expires_at, key) kept.queue;
  }

let rec without_expired ~now ~at_most kept =
  match Queue.min_elt_opt kept.queue with
  | Some (expires_at, key) when at_most > 0 && expires_at <= now ->
    without_expired ~now ~at_most:(at_most - 1) (without key kept)
  | Some _ | None -> kept

(* A new entry removes a few that have expired. So the store gets smaller again, and
   no call holds the lock for as long as it takes to remove all of them. *)
let removed_by_add = 10
let default_max_sessions = 100_000

let memory ?(max_sessions = default_max_sessions) () =
  if max_sessions <= 0 then
    invalid_arg "Session_store.memory: max_sessions has to be positive";
  let mutex = Mutex.create () in
  let kept = ref { entries = Entries.empty; count = 0; queue = Queue.empty } in
  let find key = Mutex.protect mutex (fun () -> Entries.find_opt key !kept.entries) in
  let add ~now key entry =
    let is_full =
      Mutex.protect mutex (fun () ->
        let others = without_expired ~now ~at_most:removed_by_add !kept in
        let is_full = others.count >= max_sessions in
        let others =
          match Queue.min_elt_opt others.queue with
          | Some (_, first) when is_full -> without first others
          | Some _ | None -> others
        in
        kept := with_entry key entry others;
        is_full)
    in
    if is_full then
      Kirin.Logger.warn "Session_store.memory is full: a session ended before its time"
        ~ctx:[ ("max_sessions", `Int max_sessions) ]
  in
  let replace key ~version entry =
    Mutex.protect mutex (fun () ->
      match Entries.find_opt key !kept.entries with
      | Some present when present.version = version ->
        kept := with_entry key entry !kept;
        true
      | Some _ | None -> false)
  in
  let remove key = Mutex.protect mutex (fun () -> kept := without key !kept) in
  {
    find = (fun key -> Ok (find key));
    add = (fun ~now key entry -> Ok (add ~now key entry));
    replace = (fun key ~version entry -> Ok (replace key ~version entry));
    remove = (fun key -> Ok (remove key));
  }

(* {1 In a database} *)

module Db = Kirin.Db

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
    product (fun value version expires_at -> { value; version; expires_at })
    @@ proj string (fun entry -> entry.value)
    @@ proj int (fun entry -> entry.version)
    @@ proj int (fun entry -> entry.expires_at)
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

let database db =
  let remove_expired = remove_expired (Db.server db) in
  let use f = Result.map_error Db.error_to_string (Db.use db f) in
  let replace key ~version entry =
    match
      Db.use db (fun (module C) -> C.exec_with_affected_count update (entry, key, version))
    with
    | Ok changed -> Ok (changed >= 0)
    | Error `Unsupported -> Error "the database driver does not count changed rows"
    | Error (#Db.error as error) -> Error (Db.error_to_string error)
  in
  {
    find = (fun key -> use (fun (module C) -> C.find_opt select key));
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
  Kirin.Migrate.migration ~version ~name:"kirin_sessions" ~up ~down:"DROP TABLE kirin_sessions"
