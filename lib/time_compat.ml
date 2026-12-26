(* The server sets it in the domain that starts it, and every domain reads it. *)
let clock : float Eio.Time.clock_ty Eio.Resource.t option Atomic.t = Atomic.make None

let set_clock new_clock = Atomic.set clock (Some new_clock)
let clear_clock () = Atomic.set clock None
let has_clock () = Option.is_some (Atomic.get clock)

let now () =
  match Atomic.get clock with
  | Some clock -> Eio.Time.now clock
  | None -> Unix.gettimeofday ()

let now_ms () = int_of_float (now () *. 1e3)
let now_us () = Int64.of_float (now () *. 1e6)

(* Seconds that a domain may stand still without anybody noticing. *)
let unnoticed = 0.01

let sleep seconds =
  match Atomic.get clock with
  | Some clock -> Eio.Time.sleep clock seconds
  | None ->
    if seconds > unnoticed then
      Printf.eprintf "[WARN] [Time_compat] sleep %.3fs with Unix.sleepf (no Eio clock set)\n%!" seconds;
    Unix.sleepf seconds

let timed fn =
  let start = now () in
  let result = fn () in
  (result, now () -. start)

let timed_ms fn =
  let result, seconds = timed fn in
  (result, int_of_float (seconds *. 1e3))
