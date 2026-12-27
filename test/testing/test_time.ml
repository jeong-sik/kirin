(* The clocks of a test to the nanosecond, and waiting for something to come. *)

module T = Kirin_testing
module C = T.Connection

let minute = 60.
let day = 86_400.

(* What somebody does after [seconds], and it takes many turns. *)
let later t ?(sleep = Eio.Time.sleep (T.env t)#clock) seconds fn =
  Eio.Fiber.fork ~sw:(T.switch t) (fun () ->
    if seconds > 0. then sleep seconds;
    for _ = 1 to 100 do
      Eio.Fiber.yield ()
    done;
    fn ())

(* {1 Sleep} *)

(* The wall clock is a double, and the other one counts nanoseconds. Of the times in a
   fresh test one half was rounded down on the first one. After a sleep, all of them. *)
let both_clocks () =
  let check naps seconds =
    T.run @@ fun t ->
    List.iter (T.sleep t) naps;
    let is_done = ref [] in
    let note clock () = is_done := clock :: !is_done in
    later t seconds (note "wall");
    later t seconds (note "mono") ~sleep:(Eio.Time.Mono.sleep (T.env t)#mono_clock);
    T.sleep t seconds;
    let name =
      let naps = String.concat "" (List.map (Printf.sprintf "%g s, then ") naps) in
      Printf.sprintf "%s%g s" naps seconds
    in
    Alcotest.(check (list string)) name [ "mono"; "wall" ] (List.sort compare !is_done)
  in
  for hundredths = 1 to 99 do
    check [] (Float.of_int hundredths /. 100.)
  done;
  List.iter
    (fun naps -> List.iter (check naps) [ 1.; 10.; minute; 3600. ])
    [ [ 0. ]; [ 1. ]; [ 1.; 0. ] ]

let cache () =
  T.run @@ fun t ->
  let cache = Kirin.Cache.create ~clock:(T.env t)#mono_clock () in
  Kirin.Cache.set ~ttl:0.3 cache "a" 1;
  Alcotest.(check (option int)) "it is there" (Some 1) (Kirin.Cache.get cache "a");
  T.sleep t 0.3;
  Alcotest.(check (option int)) "its time is over" None (Kirin.Cache.get cache "a")

(* The server has ten seconds for the head of a request, and looks at the clock from the
   first moment on. *)
let limit_of_a_server () =
  T.run @@ fun t ->
  T.serve t "http://localhost" (fun _ -> Kirin.text "hello");
  T.sleep t 1.;
  let slow = C.connect t "http://localhost" in
  C.send slow "GET / HT";
  T.sleep t 10.;
  let answer = C.received slow in
  Alcotest.(check bool) answer true (String.starts_with ~prefix:"HTTP/1.1 408 " answer)

(* {1 Until something comes} *)

let look_once () =
  T.run @@ fun t ->
  let looked = ref 0 and others = ref 0 in
  later t 0. (fun () -> incr others);
  T.wait_until t (fun () -> incr looked; true);
  Alcotest.(check int) "it looks at once" 1 !looked;
  Alcotest.(check int) "and does not wait for the others" 0 !others

let when_it_comes () =
  T.run @@ fun t ->
  (* [after] seconds, and then up to [late] more. *)
  let check ?within after ~late =
    let before = T.now t and has_come = ref false in
    later t after (fun () -> has_come := true);
    T.wait_until t ?within (fun () -> !has_come);
    let seconds = T.now t -. before in
    if seconds < after || seconds > after +. late +. 1e-6 then
      Alcotest.failf "%g seconds instead of %g" seconds after
  in
  check 0. ~late:0.;
  check 10. ~late:(minute /. 10_000.);
  check 1.5 ~within:2. ~late:0.001;
  (* A test may wait for longer than the patience of [run]. *)
  let month = 31. *. day in
  check (30. *. day) ~within:month ~late:(month /. 10_000.)

let at_the_last_moment () =
  T.run @@ fun t ->
  let has_come = ref false in
  later t 5. (fun () -> has_come := true);
  T.wait_until t ~within:5. (fun () -> !has_come)

let never () =
  T.run @@ fun t ->
  let ends name ?within expected ~most =
    let before = T.now t and looked = ref 0 in
    (match T.wait_until t ?within (fun () -> incr looked; false) with
     | () -> Alcotest.failf "%s: it never comes" name
     | exception Failure why ->
       let still_false = "Kirin_testing.wait_until: the condition is still false after " in
       Alcotest.(check string) name (Printf.sprintf "%s%g seconds" still_false expected) why);
    Alcotest.(check (float 1e-6)) name expected (T.now t -. before);
    if !looked > most then Alcotest.failf "%s: it has looked %d times" name !looked
  in
  (* Twice before any time has passed, and then every ten-thousandth of it. *)
  ends "a minute" minute ~most:10_002;
  (* Or every thousandth of a second. *)
  ends "as long as the test says" 5. ~within:5. ~most:5_002

let its_own_exception () =
  T.run @@ fun t ->
  Alcotest.check_raises "it comes out" Exit (fun () -> T.wait_until t (fun () -> raise Exit))

let tests =
  [
    "both clocks", `Quick, both_clocks;
    "a cache", `Quick, cache;
    "a limit of a server", `Quick, limit_of_a_server;
    "it is there already", `Quick, look_once;
    "it comes", `Quick, when_it_comes;
    "at the last moment", `Quick, at_the_last_moment;
    "it never comes", `Quick, never;
    "an exception of the condition", `Quick, its_own_exception;
  ]
