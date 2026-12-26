type state = { pid : int; random : Random.State.t }

let make () = { pid = Unix.getpid (); random = Random.State.make_self_init () }

(* Each domain has its own, so that nobody waits for a lock. *)
let key = Domain.DLS.new_key make

(* A process that was forked has a copy of the one of its parent. *)
let random () =
  let state = Domain.DLS.get key in
  if state.pid = Unix.getpid () then state.random
  else begin
    let state = make () in
    Domain.DLS.set key state;
    state.random
  end

let digits = Printf.sprintf "%016Lx"

let rec bits random =
  match Random.State.bits64 random with
  | 0L -> bits random
  | bits -> bits

let short () = digits (bits (random ()))

let long () =
  let random = random () in
  digits (bits random) ^ digits (bits random)
