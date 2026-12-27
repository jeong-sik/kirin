module Timers = Kirin_http.Timers

let tick = 0.2

(* Runs [fn] on a clock that moves on when everybody waits. *)
let with_timers ?shrink_by fn =
  Eio_mock.Backend.run_full @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.mono_clock env in
  let now () = Int64.to_float (Mtime.to_uint64_ns (Eio.Time.Mono.now clock)) /. 1e9 in
  fn ~now ~sleep:(Eio.Time.Mono.sleep clock) (Timers.create ~sw ~tick ?shrink_by clock)

let outcome = Alcotest.(result string (of_pp (fun ppf `Timeout -> Fmt.string ppf "Timeout")))

(* The difference of two times is a little off. *)
let rounding = 1e-6

(* A limit is never early, and at most a tick late. *)
let check_took name expected seconds =
  if seconds < expected -. rounding || seconds > expected +. tick +. rounding then
    Alcotest.failf "%s took %gs, not %gs" name seconds expected

let timed ~now name expected fn =
  let start = now () in
  let result = fn () in
  check_took name expected (now () -. start);
  result

let result_or_timeout () =
  with_timers @@ fun ~now ~sleep t ->
  Alcotest.check outcome "in time" (Ok "done")
    (timed ~now "in time" 3. (fun () -> Timers.within t 5. (fun _ -> sleep 3.; "done")));
  Alcotest.check outcome "too late" (Error `Timeout)
    (timed ~now "too late" 5. (fun () -> Timers.within t 5. (fun _ -> sleep 9.; "done")));
  Alcotest.check outcome "no limit" (Ok "done")
    (Timers.within t infinity (fun _ -> sleep 1000.; "done"));
  Alcotest.check_raises "its own exception" Exit (fun () ->
    ignore (Timers.within t 5. (fun _ -> sleep 3.; raise Exit)))

(* The bytes of a read that ended just now must not get lost. *)
let a_result_at_the_last_moment () =
  with_timers @@ fun ~now:_ ~sleep t ->
  Alcotest.check outcome "a result" (Ok "done")
    (Timers.within t 5. (fun _ -> Eio.Cancel.protect (fun () -> sleep 9.); "done"));
  Alcotest.check outcome "an exception" (Error `Timeout)
    (Timers.within t 5. (fun _ -> try sleep 9.; "done" with Eio.Cancel.Cancelled _ -> raise Exit))

let nested () =
  with_timers @@ fun ~now ~sleep t ->
  let both ~outer ~inner =
    match
      Timers.within t outer (fun _ ->
        match Timers.within t inner (fun _ -> sleep 100.) with
        | Ok () -> "neither"
        | Error `Timeout -> "inner")
    with
    | Ok s -> s
    | Error `Timeout -> "outer"
  in
  let check name ~outer ~inner expected =
    Alcotest.(check string) name expected
      (timed ~now name (Float.min outer inner) (fun () -> both ~outer ~inner))
  in
  check "the inner one ends first" ~outer:8. ~inner:3. "inner";
  check "the outer one ends first" ~outer:3. ~inner:8. "outer";
  check "both end at once" ~outer:3. ~inner:3. "outer"

(* The fiber is told to stop at the moment the limit ends. To take that for a
   timeout would let it go on. *)
let cancelled_from_outside () =
  with_timers @@ fun ~now:_ ~sleep t ->
  let seen = ref "nothing" in
  let run ~expire =
    let started = ref None in
    Eio.Fiber.first
      (fun () ->
        match Timers.within t 50. (fun limit -> started := Some limit; sleep 100.) with
        | Ok () -> seen := "a result"
        | Error `Timeout -> seen := "a timeout"
        | exception Eio.Cancel.Cancelled _ -> seen := "a cancellation")
      (fun () ->
        sleep 1.;
        if expire then Option.iter Timers.expire !started);
    !seen
  in
  Alcotest.(check string) "cancelled" "a cancellation" (run ~expire:false);
  Alcotest.(check string) "both" "a cancellation" (run ~expire:true)

let set () =
  with_timers @@ fun ~now ~sleep t ->
  let check name expected seconds =
    ignore
      (timed ~now name expected (fun () ->
         Timers.within t 5. (fun limit ->
           sleep 2.;
           Timers.set limit seconds;
           sleep 100.)))
  in
  check "longer" 12. 10.;
  check "shorter" 3. 1.;
  check "no limit any more" 102. infinity

let paused () =
  with_timers @@ fun ~now ~sleep t ->
  let check name expected fn =
    ignore (timed ~now name expected (fun () -> Timers.within t 5. fn))
  in
  check "a pause does not count" 25. (fun limit ->
    sleep 2.;
    Timers.paused limit (fun () -> sleep 20.);
    sleep 100.);
  check "a pause that ends with an exception" 25. (fun limit ->
    sleep 2.;
    (try Timers.paused limit (fun () -> sleep 20.; raise Exit) with Exit -> ());
    sleep 100.);
  check "set in a pause" 24. (fun limit ->
    Timers.paused limit (fun () -> sleep 20.; Timers.set limit 4.);
    sleep 100.);
  check "a pause without a limit" 120. (fun limit ->
    Timers.set limit infinity;
    Timers.paused limit (fun () -> sleep 20.);
    sleep 100.);
  check "no limit any more, since a pause" 120. (fun limit ->
    Timers.paused limit (fun () -> sleep 20.; Timers.set limit infinity);
    sleep 100.);
  let pause limit seconds () = Timers.paused limit (fun () -> sleep seconds) in
  check "two pauses at the same time" 25. (fun limit ->
    sleep 2.;
    Eio.Fiber.both (pause limit 10.) (pause limit 20.);
    sleep 100.);
  check "one that began in the other, and goes on" 28. (fun limit ->
    sleep 2.;
    Eio.Fiber.both (pause limit 10.) (fun () -> sleep 3.; pause limit 20. ());
    sleep 100.);
  check "one that began before a set, and one after it" 35. (fun limit ->
    let start_again () = sleep 1.; Timers.set limit 4.; sleep 1.; pause limit 30. () in
    Eio.Fiber.both (pause limit 5.) start_again;
    sleep 100.)

(* 5 seconds in all: two pass before the part begins, and [after] when it has
   ended. *)
let inside () =
  with_timers @@ fun ~now ~sleep t ->
  let check name ?(limit = 5.) ~after expected ~takes part =
    let said () =
      match
        Timers.within t limit (fun limit ->
          sleep 2.;
          let said = Timers.inside limit part in
          sleep after;
          said)
      with
      | Ok (Ok ()) -> "the part is done"
      | Ok (Error `Timeout) -> "the part took too long"
      | Error `Timeout -> "all of it took too long"
    in
    Alcotest.(check string) name expected (timed ~now name takes said)
  in
  check "in time" ~after:2.5 "the part is done" ~takes:7. (fun _ -> sleep 2.5);
  check "the part gets what is left" ~after:2.5 "the part took too long" ~takes:7.5
    (fun _ -> sleep 100.);
  check "and the rest has as much" ~after:100. "all of it took too long" ~takes:6.
    (fun _ -> sleep 1.);
  check "a longer limit for the part" ~after:2.5 "the part is done" ~takes:44.5
    (fun limit -> Timers.set limit 50.; sleep 40.);
  check "which is not one for the rest" ~after:100. "all of it took too long" ~takes:45.
    (fun limit -> Timers.set limit 50.; sleep 40.);
  check "no limit" ~limit:infinity ~after:100. "the part is done" ~takes:202.
    (fun _ -> sleep 100.)

(* The second part begins a second after the first one, and hangs. *)
let parts_at_the_same_time () =
  with_timers @@ fun ~now ~sleep t ->
  let check name ~first ~after expected ~takes =
    let said () =
      let part limit before takes () =
        sleep before;
        match Timers.inside limit (fun _ -> sleep takes) with
        | Ok () -> "done"
        | Error `Timeout -> "too long"
      in
      match
        Timers.within t 5. (fun limit ->
          sleep 2.;
          let one, other = Eio.Fiber.pair (part limit 0. first) (part limit 1. 100.) in
          sleep after;
          one ^ ", " ^ other)
      with
      | Ok said -> said
      | Error `Timeout -> "all of it took too long"
    in
    Alcotest.(check string) name expected (timed ~now name takes said)
  in
  check "the second gets what the limit has left" ~first:2. ~after:2.5 "done, too long"
    ~takes:8.5;
  check "and so do both when they hang" ~first:100. ~after:2.5 "too long, too long" ~takes:8.5;
  check "then the limit goes on" ~first:2. ~after:100. "all of it took too long" ~takes:9.

(* Nobody runs in it any more, but it still says until when there is time. *)
let inside_a_cancelled_limit () =
  with_timers @@ fun ~now ~sleep t ->
  let limit_of fn =
    match Timers.within t 5. fn with
    | Ok limit -> limit
    | Error `Timeout -> Alcotest.fail "it has ended"
  and part limit name expected ~takes seconds =
    Alcotest.check outcome name expected
      (timed ~now name takes (fun () ->
         Timers.inside limit (fun _ -> sleep seconds; "done")))
  in
  let limit = limit_of (fun limit -> sleep 1.; limit) in
  part limit "the first part" (Ok "done") ~takes:2. 2.;
  part limit "the second one has the rest" (Error `Timeout) ~takes:2. 100.;
  (* Another fiber still lets this one stand still when it is cancelled. *)
  let held, set_held = Eio.Promise.create () in
  let hold () = Timers.paused (Eio.Promise.await held) (fun () -> sleep 50.)
  and ask () =
    let limit =
      limit_of (fun limit -> sleep 1.; Eio.Promise.resolve set_held limit; sleep 1.; limit)
    in
    part limit "the first part after a pause" (Ok "done") ~takes:3. 3.;
    part limit "the second one after a pause" (Error `Timeout) ~takes:1. 100.
  in
  Eio.Fiber.both hold ask

let after () =
  with_timers @@ fun ~now ~sleep t ->
  let ended = ref [] in
  let start = now () in
  let limit name seconds =
    Timers.after t seconds (fun () -> ended := (name, now () -. start) :: !ended)
  in
  let _short = limit "short" 1. and _long = limit "long" 3. in
  let taken_back = limit "taken back" 2. and at_once = limit "at once" 2. in
  Timers.cancel taken_back;
  Timers.expire at_once;
  Timers.expire at_once;
  Timers.expire taken_back;
  Timers.set taken_back 1.;
  sleep 10.;
  let ended = List.rev !ended in
  Alcotest.(check (list string)) "which ones, in order" [ "at once"; "short"; "long" ]
    (List.map fst ended);
  List.iter2 (fun (name, took) expected -> check_took name expected took) ended [ 0.; 1.; 3. ]

(* Some limits end earlier, as long as there is a reason for it. *)
let shrinking () =
  let earlier = ref 0. in
  with_timers ~shrink_by:(fun () -> !earlier) @@ fun ~now ~sleep t ->
  let check name ?shrinks ?(limit = 10.) expected fn =
    earlier := 0.;
    ignore
      (timed ~now name expected (fun () ->
         Timers.within ?shrinks t limit (fun _ -> fn (); sleep 100.)))
  in
  check "one that stays as it is" 10. (fun () -> earlier := 7.);
  check "one that shrinks" ~shrinks:true 3. (fun () -> earlier := 7.);
  check "one without a reason" ~shrinks:true 10. ignore;
  check "a reason to end at once" ~shrinks:true 0. (fun () -> earlier := 50.);
  check "a reason that comes late" ~shrinks:true 8. (fun () -> sleep 8.; earlier := 7.);
  check "a reason that goes away" ~shrinks:true 10. (fun () ->
    earlier := 5.;
    sleep 4.;
    earlier := 0.);
  check "no limit" ~shrinks:true ~limit:infinity 100. (fun () -> earlier := infinity)

(* Without a limit the fiber that looks at them sleeps, instead of waking up
   for nothing. The mock clock would go on for ever otherwise. *)
let rests () =
  Alcotest.check_raises "nothing is left to do" Eio_mock.Backend.Deadlock_detected (fun () ->
    with_timers @@ fun ~now:_ ~sleep t ->
    ignore (Timers.within t 5. (fun _ -> sleep 1.));
    Eio.Fiber.await_cancel ())

let many_at_once =
  QCheck2.Test.make ~name:"many at once" ~count:100
    QCheck2.Gen.(list_size (int_range 1 30) (pair (int_range 0 100) (int_range 0 100)))
    (fun waits ->
      with_timers @@ fun ~now ~sleep t ->
      Eio.Fiber.List.map
        (fun (limit, work) ->
          let limit = float limit /. 10. and work = float work /. 10. in
          let start = now () in
          let result = Timers.within t limit (fun _ -> sleep work) in
          let took = now () -. start in
          match result with
          | Ok () -> abs_float (took -. work) < 1e-6 && work <= limit +. tick +. 1e-6
          | Error `Timeout -> took >= limit && took <= limit +. tick +. 1e-6 && took < work +. 1e-6)
        waits
      |> List.for_all Fun.id)

(* The list of the limits belongs to the domain that looks at them. *)
let another_domain () =
  with_timers @@ fun ~now:_ ~sleep:_ t ->
  let limit = Timers.after t 5. ignore in
  let is_refused fn =
    Domain.join
      (Domain.spawn (fun () ->
         match fn () with () -> false | exception Invalid_argument _ -> true))
  in
  Alcotest.(check (list bool)) "it can neither begin a limit nor set one" [ true; true ]
    [
      is_refused (fun () -> ignore (Timers.after t 5. ignore : Timers.limit));
      is_refused (fun () -> Timers.set limit 9.);
    ]

let tests =
  [
    Alcotest.test_case "a result or a timeout" `Quick result_or_timeout;
    Alcotest.test_case "a result at the last moment" `Quick a_result_at_the_last_moment;
    Alcotest.test_case "nested" `Quick nested;
    Alcotest.test_case "cancelled from outside" `Quick cancelled_from_outside;
    Alcotest.test_case "set" `Quick set;
    Alcotest.test_case "paused" `Quick paused;
    Alcotest.test_case "inside" `Quick inside;
    Alcotest.test_case "inside, at the same time" `Quick parts_at_the_same_time;
    Alcotest.test_case "inside a cancelled limit" `Quick inside_a_cancelled_limit;
    Alcotest.test_case "after" `Quick after;
    Alcotest.test_case "shrinking" `Quick shrinking;
    Alcotest.test_case "rests without limits" `Quick rests;
    Alcotest.test_case "another domain" `Quick another_domain;
    QCheck_alcotest.to_alcotest many_at_once;
  ]
