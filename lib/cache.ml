type ('k, 'v) entry = {
  value : 'v;
  expires : float;  (* in seconds, on the clock of the cache *)
  mutable place : 'k Lwt_dllist.node;  (* in [by_use] *)
}

type 'v outcome =
  | Value of 'v
  | Raised of exn * Printexc.raw_backtrace
  | Abandoned  (* The request of the one who computed has ended. *)

type ('k, 'v) t = {
  now : unit -> float;
  max_size : int;
  default_ttl : float;
  mutex : Mutex.t;  (* for everything below *)
  entries : ('k, ('k, 'v) entry) Hashtbl.t;
  mutable by_use : 'k Lwt_dllist.t;  (* The key that was used last is on the left. *)
  running : ('k, 'v outcome Eio.Promise.t) Hashtbl.t;
  mutable hits : int;
  mutable misses : int;
  mutable evictions : int;
  mutable expirations : int;
}

type stats = {
  hits : int;
  misses : int;
  evictions : int;
  expirations : int;
  current_size : int;
  max_size : int;
}

let checked_ttl name ttl =
  if Float.is_nan ttl then invalid_arg (Printf.sprintf "Cache.%s: ttl is NaN" name);
  ttl

let seconds time = Int64.to_float (Mtime.to_uint64_ns time) /. 1e9
let default_max_size = 1000

(* Clients can often choose the keys. If the hash function was the same in every
   program, they could look for keys that share one place in the table, and make
   it slow. *)
let table () = Hashtbl.create ~random:true 64

let create ?clock ?(max_size = default_max_size) ?(default_ttl = infinity) () =
  if max_size < 0 then invalid_arg "Cache.create: max_size is negative";
  let now =
    match clock with
    | Some clock -> fun () -> seconds (Eio.Time.Mono.now clock)
    | None -> fun () -> seconds (Mtime_clock.now ())
  in
  {
    now;
    max_size;
    default_ttl = checked_ttl "create" default_ttl;
    mutex = Mutex.create ();
    entries = table ();
    by_use = Lwt_dllist.create ();
    running = table ();
    hits = 0;
    misses = 0;
    evictions = 0;
    expirations = 0;
  }

(* -- For the one who holds the mutex ------------------------------------------ *)

let forget t key entry =
  Lwt_dllist.remove entry.place;
  Hashtbl.remove t.entries key

let find t ~now key =
  match Hashtbl.find_opt t.entries key with
  | None -> None
  | Some entry when entry.expires <= now ->
    forget t key entry;
    t.expirations <- t.expirations + 1;
    None
  | Some entry ->
    Lwt_dllist.remove entry.place;
    entry.place <- Lwt_dllist.add_l key t.by_use;
    Some entry.value

let store t key value ~expires =
  Option.iter (forget t key) (Hashtbl.find_opt t.entries key);
  Hashtbl.add t.entries key { value; expires; place = Lwt_dllist.add_l key t.by_use };
  if Hashtbl.length t.entries > t.max_size then
    Option.iter
      (fun oldest ->
        Hashtbl.remove t.entries oldest;
        t.evictions <- t.evictions + 1)
      (Lwt_dllist.take_opt_r t.by_use)

(* -- Values that are there ------------------------------------------------------ *)

let get t key =
  let now = t.now () in
  Mutex.protect t.mutex @@ fun () ->
  let value = find t ~now key in
  if Option.is_some value then t.hits <- t.hits + 1 else t.misses <- t.misses + 1;
  value

let set ?ttl t key value =
  let ttl = checked_ttl "set" (Option.value ttl ~default:t.default_ttl) in
  let expires = t.now () +. ttl in
  Mutex.protect t.mutex @@ fun () ->
  Hashtbl.remove t.running key;
  store t key value ~expires

let remove t key =
  let now = t.now () in
  Mutex.protect t.mutex @@ fun () ->
  Hashtbl.remove t.running key;
  match Hashtbl.find_opt t.entries key with
  | None -> false
  | Some entry ->
    forget t key entry;
    entry.expires > now

let remove_if t chosen =
  let entries =
    Mutex.protect t.mutex @@ fun () ->
    Hashtbl.reset t.running;
    Hashtbl.fold (fun key entry entries -> (key, entry) :: entries) t.entries []
  in
  let chosen = List.filter (fun (key, entry) -> chosen key entry.value) entries in
  let forget_if_still_there (key, entry) =
    match Hashtbl.find_opt t.entries key with
    | Some current when current == entry -> forget t key entry
    | Some _ | None -> ()
  in
  Mutex.protect t.mutex @@ fun () -> List.iter forget_if_still_there chosen

let clear t =
  Mutex.protect t.mutex @@ fun () ->
  Hashtbl.reset t.running;
  Hashtbl.reset t.entries;
  t.by_use <- Lwt_dllist.create ()

let stats t =
  Mutex.protect t.mutex @@ fun () ->
  {
    hits = t.hits;
    misses = t.misses;
    evictions = t.evictions;
    expirations = t.expirations;
    current_size = Hashtbl.length t.entries;
    max_size = t.max_size;
  }

(* -- Values that are computed ------------------------------------------------------ *)

type 'v turn =
  | Found of 'v
  | Wait_for of 'v outcome Eio.Promise.t
  | Compute

(* [promise] is for the ones who come while the value is computed. *)
let turn t key promise =
  let now = t.now () in
  Mutex.protect t.mutex @@ fun () ->
  match Hashtbl.find_opt t.running key with
  | Some running -> Wait_for running
  | None -> (
      match find t ~now key with
      | Some value -> Found value
      | None ->
        Hashtbl.add t.running key promise;
        Compute)

(* The end of a computation. If [key] was changed or removed in the meantime, the
   table has another promise for it, or none. *)
let finish t key ~ttl ~keep (promise, resolver) outcome =
  let expires = t.now () +. ttl in
  Mutex.protect t.mutex (fun () ->
    match Hashtbl.find_opt t.running key with
    | Some running when running == promise -> (
        Hashtbl.remove t.running key;
        match outcome with
        | Value value when keep value -> store t key value ~expires
        | Value _ | Raised _ | Abandoned -> ())
    | Some _ | None -> ());
  Eio.Promise.resolve resolver outcome

let is_end_of_request = function
  | Eio.Cancel.Cancelled _ -> true
  | _ -> With_or_without_eio.is_cancelled ()

(* [keep] runs while the mutex is held. *)
let rec get_or_compute ~ttl ~keep t key compute =
  match get t key with
  | Some value -> value
  | None -> (
      let ((promise, _) as computation) = Eio.Promise.create () in
      match turn t key promise with
      | Found value -> value
      | Wait_for running -> (
          match Eio.Promise.await running with
          | Value value when keep value -> value
          | Value _ -> get_or_compute ~ttl ~keep t key compute
          | Raised (error, backtrace) -> Printexc.raise_with_backtrace error backtrace
          | Abandoned -> get_or_compute ~ttl ~keep t key compute
          (* Only the fibers of Eio can wait. *)
          | exception Effect.Unhandled _ -> compute ())
      | Compute -> (
          match compute () with
          | value ->
            finish t key ~ttl ~keep computation (Value value);
            value
          | exception error ->
            let backtrace = Printexc.get_raw_backtrace () in
            finish t key ~ttl ~keep computation
              (if is_end_of_request error then Abandoned else Raised (error, backtrace));
            Printexc.raise_with_backtrace error backtrace))

let get_or_set ?ttl t key compute =
  let ttl = checked_ttl "get_or_set" (Option.value ttl ~default:t.default_ttl) in
  get_or_compute ~ttl ~keep:(fun _ -> true) t key compute

let get_or_set_result ?ttl t key compute =
  let ttl = checked_ttl "get_or_set_result" (Option.value ttl ~default:t.default_ttl) in
  get_or_compute ~ttl ~keep:Result.is_ok t key compute
