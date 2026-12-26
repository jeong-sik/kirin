type t = {
  max_requests : int;
  max_unsent : int;
  requests : int Atomic.t;
  unsent : int Atomic.t;  (* bytes *)
}

let create ~requests ~unsent =
  if requests < 1 then invalid_arg "Kirin_http.Load.create: requests < 1";
  if unsent < 1 then invalid_arg "Kirin_http.Load.create: unsent < 1";
  {
    max_requests = requests;
    max_unsent = unsent;
    requests = Atomic.make 0;
    unsent = Atomic.make 0;
  }

let max_requests t = t.max_requests
let max_unsent t = t.max_unsent
let requests t = Atomic.get t.requests
let unsent t = Atomic.get t.unsent
let add counter n = ignore (Atomic.fetch_and_add counter n : int)
let add_unsent t n = add t.unsent n

let during_request t fn =
  add t.requests 1;
  Fun.protect fn ~finally:(fun () -> add t.requests (-1))

type full =
  | Too_many_requests of int
  | Too_much_unsent of int

let pp_full ppf = function
  | Too_many_requests most ->
    Format.fprintf ppf "more than %d requests at the same time" most
  | Too_much_unsent most ->
    Format.fprintf ppf "responses of %d bytes or more wait for their clients" most

let full t =
  if requests t > t.max_requests then Some (Too_many_requests t.max_requests)
  else if unsent t >= t.max_unsent then Some (Too_much_unsent t.max_unsent)
  else None

let rises_from = 0.25
let is_highest_at = 0.5

let pressure t =
  let used = float_of_int (unsent t) /. float_of_int t.max_unsent in
  Float.max 0. (Float.min 1. ((used -. rises_from) /. (is_highest_at -. rises_from)))
