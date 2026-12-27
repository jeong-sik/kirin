(* The server sets it in the domain that starts it, and every domain reads it. *)
let clock : float Eio.Time.clock_ty Eio.Resource.t option Atomic.t = Atomic.make None

let set_clock new_clock = Atomic.set clock (Some new_clock)
let clear_clock () = Atomic.set clock None
let has_clock () = Option.is_some (Atomic.get clock)

let restoring_clock fn =
  let before = Atomic.get clock in
  Fun.protect fn ~finally:(fun () -> Atomic.set clock before)

let now () =
  match Atomic.get clock with
  | Some clock -> Eio.Time.now clock
  | None -> Unix.gettimeofday ()

let now_ms () = int_of_float (now () *. 1e3)
let now_us () = Int64.of_float (now () *. 1e6)

let sleep seconds =
  match Atomic.get clock with
  | Some clock -> Eio.Time.sleep clock seconds
  | None -> Eio_unix.sleep seconds

let timed fn =
  let start = now () in
  let result = fn () in
  (result, now () -. start)

let timed_ms fn =
  let result, seconds = timed fn in
  (result, int_of_float (seconds *. 1e3))
