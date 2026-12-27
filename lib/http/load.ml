type t = {
  max_requests : int;
  max_unsent : int;
  requests : int Atomic.t;
  waiting : int Atomic.t;
  texts : Unsent.t;
}

let create ~requests ~unsent =
  if requests < 1 then invalid_arg "Kirin_http.Load.create: requests < 1";
  if unsent < 1 then invalid_arg "Kirin_http.Load.create: unsent < 1";
  {
    max_requests = requests;
    max_unsent = unsent;
    requests = Atomic.make 0;
    waiting = Atomic.make 0;
    texts = Unsent.create ();
  }

let max_requests t = t.max_requests
let max_unsent t = t.max_unsent
let requests t = Atomic.get t.requests
let waiting t = Atomic.get t.waiting
let unsent t = Unsent.bytes t.texts

type full =
  | Too_many_requests of int
  | Too_much_unsent of int

let pp_full ppf = function
  | Too_many_requests most ->
    Format.fprintf ppf "more than %d requests at the same time" most
  | Too_much_unsent most ->
    Format.fprintf ppf "responses of %d bytes or more wait for their clients" most

(* Two domains that want the last place at the same time do not both go without it, as they
   would if each counted itself first and looked then. *)
let rec has_taken_place t =
  let taken = requests t in
  taken < t.max_requests
  && (Atomic.compare_and_set t.requests taken (taken + 1) || has_taken_place t)

let during_request t fn =
  if unsent t >= t.max_unsent then fn (Error (Too_much_unsent t.max_unsent))
  else if has_taken_place t then
    Fun.protect (fun () -> fn (Ok ())) ~finally:(fun () -> Atomic.decr t.requests)
  else fn (Error (Too_many_requests t.max_requests))

let while_kept t texts fn = Unsent.during t.texts texts fn

let while_sent t texts fn =
  Atomic.incr t.waiting;
  Fun.protect
    (fun () -> while_kept t texts fn)
    ~finally:(fun () -> Atomic.decr t.waiting)

let rises_from = 0.25
let is_highest_at = 0.5

let pressure t =
  let share used most = float_of_int used /. float_of_int most in
  let used = Float.max (share (unsent t) t.max_unsent) (share (waiting t) t.max_requests) in
  Float.max 0. (Float.min 1. ((used -. rises_from) /. (is_highest_at -. rises_from)))

let is_swamped t = waiting t >= t.max_requests
