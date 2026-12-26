type session = { id : string; owner : string; calls : Calls.t; used : float }

type t = {
  lock : Mutex.t;
  by_id : (string, session Lwt_dllist.node) Hashtbl.t;
  by_use : session Lwt_dllist.t;  (* the one that was used last is at the right *)
}

let longest_pause = 24. *. 60. *. 60.
let most_sessions = 10_000
let create () = { lock = Mutex.create (); by_id = Hashtbl.create 16; by_use = Lwt_dllist.create () }

(* These two want the lock. *)

let put t session = Hashtbl.replace t.by_id session.id (Lwt_dllist.add_r session t.by_use)

let take t ~now ~owner id =
  match Hashtbl.find_opt t.by_id id with
  | Some node when String.equal (Lwt_dllist.get node).owner owner ->
    let session = Lwt_dllist.get node in
    Lwt_dllist.remove node;
    Hashtbl.remove t.by_id id;
    if now -. session.used > longest_pause then None else Some session
  | Some _ | None -> None

let start t ~now ~owner =
  let id = Kirin.Secure_random.random_base64url 32 in
  Mutex.protect t.lock (fun () ->
    if Hashtbl.length t.by_id >= most_sessions then
      Option.iter (fun oldest -> Hashtbl.remove t.by_id oldest.id) (Lwt_dllist.take_opt_l t.by_use);
    put t { id; owner; calls = Calls.create (); used = now });
  id

let find t ~now ~owner id =
  Mutex.protect t.lock (fun () ->
    let session = take t ~now ~owner id in
    Option.iter (fun session -> put t { session with used = now }) session;
    Option.map (fun session -> session.calls) session)

let stop t ~now ~owner id =
  match Mutex.protect t.lock (fun () -> take t ~now ~owner id) with
  | None -> false
  | Some session ->
    Calls.cancel_all session.calls;
    true
