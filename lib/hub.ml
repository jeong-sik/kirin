type 'a t = {
  name : string;  (* no other hub has it, not even after a restart *)
  lock : Mutex.t;  (* nobody waits for a fiber while holding it *)
  changed : Eio.Condition.t;
  (* Message number [n] is in [kept.(n mod Array.length kept)], until message
     [n + Array.length kept] takes its place. *)
  kept : 'a option array;
  mutable published : int;  (* also the number of the next message *)
  mutable closed : bool;
}

type 'a subscription = {
  hub : 'a t;
  mutable at : int;  (* the number of the next message for this one *)
}

type 'a news = Message of 'a | Missed of int | Closed

let default_keep = 1000

let create ?(keep = default_keep) () =
  if keep < 1 then invalid_arg "Hub.create: keep must be at least 1";
  {
    name = Printf.sprintf "%Lx" (Random.State.bits64 (Random.State.make_self_init ()));
    lock = Mutex.create ();
    changed = Eio.Condition.create ();
    kept = Array.make keep None;
    published = 0;
    closed = false;
  }

let publish t message =
  Mutex.protect t.lock (fun () ->
    if not t.closed then begin
      t.kept.(t.published mod Array.length t.kept) <- Some message;
      t.published <- t.published + 1
    end);
  Eio.Condition.broadcast t.changed

let close t =
  Mutex.protect t.lock (fun () -> t.closed <- true);
  Eio.Condition.broadcast t.changed

let oldest t = max 0 (t.published - Array.length t.kept)

let subscribe ?(recent = 0) t =
  Mutex.protect t.lock (fun () ->
    { hub = t; at = max (oldest t) (t.published - max 0 recent) })

let poll s =
  let t = s.hub in
  Mutex.protect t.lock (fun () ->
    let missed = oldest t - s.at in
    if missed > 0 then begin
      s.at <- oldest t;
      Some (Missed missed)
    end
    else
      match t.kept.(s.at mod Array.length t.kept) with
      | Some message when s.at < t.published ->
        s.at <- s.at + 1;
        Some (Message message)
      | Some _ | None -> if t.closed then Some Closed else None)

(* [publish] may run in another domain between the look at the messages and the
   wait. [loop_no_mutex] looks again then. *)
let next s =
  match poll s with
  | Some news -> news
  | None -> Eio.Condition.loop_no_mutex s.hub.changed (fun () -> poll s)

let position s = Printf.sprintf "%s-%d" s.hub.name s.at

let resume t position =
  match String.split_on_char '-' position with
  | [ name; number ] when String.equal name t.name -> (
    match int_of_string_opt number with
    | Some at when String.equal number (string_of_int at) ->
      Mutex.protect t.lock (fun () ->
        if oldest t <= at && at <= t.published then Some { hub = t; at } else None)
    | Some _ | None -> None)
  | _ -> None
