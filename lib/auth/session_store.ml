type entry = { value : string; version : int; expires_at : int }

type t = {
  find : string -> (entry option, string) result;
  add : now:int -> string -> entry -> (unit, string) result;
  replace : string -> version:int -> entry -> (bool, string) result;
  remove : string -> (unit, string) result;
}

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
