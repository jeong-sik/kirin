(* Several domains for the tests of Kirin.Owner. The domains, the sockets and the clock are
   real ones. No test needs a certain speed: who waits for somebody else is told by a promise or
   an atomic. *)

module Owner = Kirin.Owner

exception Out_of_stock

(* Seconds, far more than any of these tests needs. *)
let patience = 20.

let with_patience env fn = Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) patience fn

(* [fn] runs in the domain of the owner. *)
let with_owner fn =
  Eio_main.run @@ fun env ->
  with_patience env @@ fun () ->
  Eio.Switch.run @@ fun sw -> fn ~env (Owner.here ~sw)

let elsewhere env fn = Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) fn

(* [fn] gets an owner in a domain of its own, with the switch that this one ends with. A test
   may let it fail with [Out_of_stock]. *)
let with_another_owner ~env fn =
  let ready, set_ready = Eio.Promise.create () and is_over, end_it = Eio.Promise.create () in
  let be_the_owner () =
    match
      elsewhere env @@ fun () ->
      Eio.Switch.run @@ fun sw ->
      Eio.Promise.resolve set_ready (Owner.here ~sw, sw);
      Eio.Promise.await is_over
    with
    | () | exception Out_of_stock -> ()
  in
  let use () =
    let owner, sw = Eio.Promise.await ready in
    Fun.protect (fun () -> fn owner ~sw) ~finally:(Eio.Promise.resolve end_it)
  in
  snd (Eio.Fiber.pair be_the_owner use)

(* Nothing else happens in this domain meanwhile. *)
let keep_busy_until is_so =
  let start = Unix.gettimeofday () in
  while not (Atomic.get is_so) do
    if Unix.gettimeofday () -. start > patience /. 2. then
      Alcotest.fail "the other domain waits for this one";
    Domain.cpu_relax ()
  done

let domain =
  Alcotest.testable (fun ppf (id : Domain.id) -> Format.pp_print_int ppf (id :> int)) ( = )
