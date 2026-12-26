(* Work that is done again and again, on clocks that move on when everybody waits. That
   a signal ends it is tested in test/lifecycle. *)

module Schedule = Kirin.Schedule
module Mock = Eio_mock.Clock.Mono

(* The clock on the wall, which goes like the other one until somebody sets it. *)
module Wall = struct
  type t = { mono : Mock.t; mutable ahead : float }
  type time = float

  let since_start t = Int64.to_float (Mtime.to_uint64_ns (Eio.Time.Mono.now t.mono)) /. 1e9
  let now t = since_start t +. t.ahead
  let sleep_until t time = Eio.Time.Mono.sleep t.mono (time -. now t)
end

type world = {
  wall : Wall.t;
  env :
    < clock : float Eio.Time.clock_ty Eio.Resource.t
    ; mono_clock : Eio.Time.Mono.ty Eio.Resource.t >;
}

(* 2026-12-26 12:00:00 UTC. *)
let noon = 1_798_286_400.
let day = 86_400.

let in_a_world test =
  Eio_mock.Backend.run_full @@ fun mock ->
  let wall = { Wall.mono = mock#mono_clock; ahead = noon } in
  let clock = Eio.Resource.T (wall, Eio.Time.Pi.clock (module Wall)) in
  test
    {
      wall;
      env =
        object
          method clock = clock
          method mono_clock = (mock#mono_clock :> Eio.Time.Mono.ty Eio.Resource.t)
        end;
    }

let now world = Wall.since_start world.wall
let sleep world seconds = Eio.Time.Mono.sleep world.env#mono_clock seconds

(* Does the work until [during] seconds are over. *)
let run_for world during schedule =
  let stop, set_stop = Eio.Promise.create () in
  Eio.Fiber.both
    (fun () -> Schedule.run ~stop ~env:world.env schedule)
    (fun () -> sleep world during; Eio.Promise.resolve set_stop ())

(* The seconds since the start of this at which a run begins. Run number [n], from 1 on,
   does [fn n]. *)
let runs world ~during make fn =
  let start = now world and begun = ref [] in
  run_for world during
    [ make (fun () -> begun := (now world -. start) :: !begun; fn (List.length !begun)) ];
  List.rev !begun

let every ?(time_limit = infinity) pause = Schedule.every pause ~name:"work" ~time_limit

let first n list = List.filteri (fun i _ -> i < n) list

let rec differences = function
  | a :: (b :: _ as rest) -> (b -. a) :: differences rest
  | [ _ ] | [] -> []

(* From the beginning of a run to that of the next one, for the first ones. *)
let check_differences name expected begun =
  Alcotest.(check (list (float 1e-3))) name expected
    (first (List.length expected) (differences begun))

(* {1 Every so many seconds} *)

let the_pause () =
  in_a_world @@ fun world ->
  check_differences "from the end of a run" [ 15.; 15.; 15.; 15. ]
    (runs world ~during:100. (every 10.) (fun _ -> sleep world 5.; Ok ()))

let the_first_run () =
  in_a_world @@ fun world ->
  let check ~pause ~within =
    let one _ = List.hd (runs world ~during:pause (every pause) (fun _ -> Ok ())) in
    let moments = List.init 10 one in
    List.iter
      (fun moment ->
        if moment < 0. || moment > within then
          Alcotest.failf "every %gs: the first run came after %gs" pause moment)
      moments;
    Alcotest.(check int) "at another moment each time" 10
      (List.length (List.sort_uniq Float.compare moments))
  in
  check ~pause:10. ~within:10.;
  check ~pause:3600. ~within:60.

let failures () =
  in_a_world @@ fun world ->
  let check name ~pause fn expected =
    check_differences name expected (runs world ~during:50_000. (every pause) fn)
  in
  let works_from n run = if run < n then Error "no" else Ok () in
  check "shorter pauses begin with their own" ~pause:5. (works_from 100) [ 5.; 10.; 20.; 40.; 80. ];
  check "a minute, twice as long each time, an hour at most" ~pause:600. (works_from 9)
    [ 60.; 120.; 240.; 480.; 960.; 1920.; 3600.; 3600.; 600.; 600. ];
  check "also when the usual pause is longer" ~pause:7200. (works_from 3) [ 60.; 120.; 7200. ];
  check "after a success it begins again" ~pause:600.
    (fun run -> if run mod 3 = 0 then Ok () else Error "no")
    [ 60.; 120.; 600.; 60.; 120.; 600. ];
  check "an exception" ~pause:600. (fun _ -> raise Exit) [ 60.; 120. ];
  check "a cancellation of somebody else" ~pause:600.
    (fun _ -> raise (Eio.Cancel.Cancelled Exit))
    [ 60.; 120. ]

let the_time_limit () =
  in_a_world @@ fun world ->
  let check name ?time_limit fn expected =
    check_differences name expected (runs world ~during:3e5 (every ?time_limit 600.) fn)
  in
  check "cancelled, and tried again" ~time_limit:30.
    (fun _ -> sleep world 100.; Ok ())
    [ 30. +. 60.; 30. +. 120. ];
  check "what comes too late does not count" ~time_limit:30.
    (fun _ -> Eio.Cancel.protect (fun () -> sleep world 50.); Ok ())
    [ 50. +. 60.; 50. +. 120. ];
  check "no limit" (fun _ -> sleep world 1e5; Ok ()) [ 1e5 +. 600. ]

let one_at_a_time () =
  in_a_world @@ fun world ->
  let at_work = ref 0 and most = ref 0 in
  let stubborn _ =
    incr at_work;
    most := max !most !at_work;
    Eio.Cancel.protect (fun () -> sleep world 50.);
    decr at_work;
    Ok ()
  in
  check_differences "it waits for the end" [ 51.; 52.; 54. ]
    (runs world ~during:1000. (every ~time_limit:2. 1.) stubborn);
  Alcotest.(check int) "never two at once" 1 !most

let each_for_itself () =
  in_a_world @@ fun world ->
  let count = ref 0 in
  run_for world 1000.
    [
      every 10. Eio.Fiber.await_cancel;
      every 10. (fun () -> raise Exit);
      every 10. (fun () -> incr count; Ok ());
    ];
  if !count < 99 then Alcotest.failf "the others held it up: %d runs" !count

(* {1 Once a day} *)

let stamp time =
  let { Unix.tm_year; tm_mon; tm_mday; tm_hour; tm_min; tm_sec; _ } = Unix.gmtime time in
  Printf.sprintf "%d-%02d-%02d %02d:%02d:%02d" (tm_year + 1900) (tm_mon + 1) tm_mday tm_hour tm_min
    tm_sec

(* What the clock on the wall shows in UTC when a run begins, in three days. *)
let stamps ?(at = (3, 30)) ?(utc_offset = 9.) world fn =
  let begun = ref [] in
  let fn () =
    begun := stamp (Wall.now world.wall) :: !begun;
    fn (List.length !begun)
  in
  run_for world (3. *. day) [ Schedule.daily ~at ~utc_offset ~name:"work" ~time_limit:infinity fn ];
  List.rev !begun

let check_stamps = Alcotest.(check (list string))

let the_time_of_the_day () =
  let check name at utc_offset expected =
    in_a_world @@ fun world ->
    check_stamps name expected (first 2 (stamps ~at ~utc_offset world (fun _ -> Ok ())))
  in
  check "Seoul" (3, 30) 9. [ "2026-12-26 18:30:00"; "2026-12-27 18:30:00" ];
  check "Greenwich" (0, 0) 0. [ "2026-12-27 00:00:00"; "2026-12-28 00:00:00" ];
  check "Nepal" (6, 0) 5.75 [ "2026-12-27 00:15:00"; "2026-12-28 00:15:00" ];
  check "Newfoundland" (23, 59) (-3.5) [ "2026-12-27 03:29:00"; "2026-12-28 03:29:00" ];
  check "where the day begins first" (0, 15) 14. [ "2026-12-27 10:15:00"; "2026-12-28 10:15:00" ];
  check "where it begins last" (0, 15) (-12.) [ "2026-12-26 12:15:00"; "2026-12-27 12:15:00" ];
  check "just now" (12, 0) 0. [ "2026-12-27 12:00:00"; "2026-12-28 12:00:00" ]

let a_time_during_a_run () =
  in_a_world @@ fun world ->
  check_stamps "it is left out" [ "2026-12-26 18:30:00"; "2026-12-28 18:30:00" ]
    (stamps world (fun _ -> sleep world (25. *. 3600.); Ok ()))

let a_bad_day () =
  in_a_world @@ fun world ->
  let the_next_day = noon +. (1.25 *. day) in
  let begun =
    stamps world (fun _ -> if Wall.now world.wall < the_next_day then Error "no" else Ok ())
  in
  check_stamps "it tries again"
    [ "2026-12-26 18:30:00"; "2026-12-26 18:31:00"; "2026-12-26 18:33:00"; "2026-12-26 18:37:00" ]
    (first 4 begun);
  check_stamps "and at its time"
    [ "2026-12-27 18:30:00"; "2026-12-28 18:30:00" ]
    (List.filter (fun stamp -> stamp >= "2026-12-27 18:00") begun)

let somebody_sets_the_clock () =
  let set world by = world.wall.ahead <- world.wall.ahead +. by in
  let ten_years = 3652. *. day in
  let check name ?(before = 0.) ?(waiting = 0.) ?(at_work = 0.) expected =
    in_a_world @@ fun world ->
    set world before;
    let begun = ref [] in
    Eio.Fiber.both
      (fun () ->
        begun := stamps world (fun run -> if run = 1 then set world at_work; Ok ()))
      (fun () -> sleep world 3590.; set world waiting);
    check_stamps name expected (first 2 !begun)
  in
  let as_ever = [ "2026-12-26 18:30:00"; "2026-12-27 18:30:00" ] in
  check "a little back after a run" ~at_work:(-2.) as_ever;
  check "an hour ahead" ~waiting:3600. as_ever;
  check "an hour back" ~waiting:(-3600.) as_ever;
  check "ten years back, before a run" ~before:ten_years ~waiting:(-.ten_years) as_ever;
  check "ten years back, after a run" ~before:ten_years ~at_work:(-.ten_years)
    [ "2036-12-25 18:30:00"; "2026-12-27 18:30:00" ];
  (* It is 12:59:50, and at once 22:59:50. That is seen when a minute is over. *)
  check "past the time" ~waiting:(10. *. 3600.) [ "2026-12-26 23:00:00"; "2026-12-27 18:30:00" ]

(* {1 The end} *)

(* The seconds from the stop to the end. The work is at work when the stop comes, and
   does [fn] then. *)
let after_the_stop ?grace world fn =
  let stop, set_stop = Eio.Promise.create () in
  let stopped = ref 0. and count = ref 0 in
  Eio.Fiber.both
    (fun () ->
      Schedule.run ~stop ?grace ~env:world.env
        [ every 1. (fun () -> incr count; Eio.Promise.await stop; fn (); Ok ()) ])
    (fun () -> sleep world 1000.; stopped := now world; Eio.Promise.resolve set_stop ());
  Alcotest.(check int) "nothing else begins" 1 !count;
  now world -. !stopped

let check_seconds = Alcotest.(check (float 1e-3))

let stopping () =
  in_a_world @@ fun world ->
  let idle schedule =
    let start = now world in
    run_for world 1000. schedule;
    now world -. start
  in
  check_seconds "nothing to do" 1000. (idle []);
  check_seconds "nothing at work" 1000. (idle [ every 3600. (fun () -> Ok ()) ]);
  let ended = ref false in
  check_seconds "a run ends" 5. (after_the_stop world (fun () -> sleep world 5.; ended := true));
  Alcotest.(check bool) "all of it" true !ended;
  check_seconds "a run that is too slow" 8. (after_the_stop world (fun () -> sleep world 100.));
  check_seconds "less patience" 2.
    (after_the_stop ~grace:2. world (fun () -> sleep world 100.))

(* Without [stop] it waits for a signal, which the event loop of the mocks cannot do. When
   it ends for another reason, as here, SIGTERM does again what it did before. *)
let the_signals () =
  Eio_main.run @@ fun env ->
  let ends_the_program () =
    let behaviour = Sys.signal Sys.sigterm Sys.Signal_default in
    Sys.set_signal Sys.sigterm behaviour;
    behaviour = Sys.Signal_default
  in
  Eio.Fiber.first
    (fun () -> Schedule.run ~env [])
    (fun () ->
      Eio.Fiber.yield ();
      Alcotest.(check bool) "taken" false (ends_the_program ()));
  Alcotest.(check bool) "given back" true (ends_the_program ())

(* The work never hears of a stop here. *)
let cancelled_at_work world fn =
  let never, _ = Eio.Promise.create () in
  Eio.Fiber.first
    (fun () -> Schedule.run ~stop:never ~env:world.env [ every 1. fn ])
    (fun () -> sleep world 100.)

(* {1 The log} *)

let contains text part =
  let length = String.length part in
  let rec from i =
    i + length <= String.length text && (String.sub text i length = part || from (i + 1))
  in
  from 0

(* The logger is not started here, so it writes at once. *)
let log_of fn =
  let path = Filename.temp_file "kirin-schedule" ".log" in
  Fun.protect ~finally:(fun () -> Sys.remove path) @@ fun () ->
  Out_channel.with_open_bin path (fun output ->
    Kirin.Logger.configure ~format:`Text ~output ();
    Fun.protect ~finally:(fun () -> Kirin.Logger.configure ~format:`Json ~output:stderr ()) fn);
  In_channel.with_open_bin path In_channel.input_all

let check_log log wanted =
  Alcotest.(check bool) (Printf.sprintf "%S in %S" wanted log) true (contains log wanted)

let what_the_log_says () =
  in_a_world @@ fun world ->
  let log ?time_limit fn =
    log_of (fun () -> ignore (runs world ~during:1000. (every ?time_limit 600.) fn : float list))
  in
  let failures =
    log (function 1 -> Error "no answer" | 2 -> failwith "odd" | _ -> Ok ())
  in
  check_log failures "Failed: work (1 in a row, next try within 60s): no answer";
  check_log failures "Failed: work (2 in a row, next try within 120s): Failure(\"odd\")";
  check_log failures "Works again: work, after 2 failures";
  (* The first line comes at once: a run that never ends has no other. *)
  let too_slow =
    log ~time_limit:30. (fun _ ->
      Eio.Cancel.protect (fun () -> sleep world 50.);
      Kirin.Logger.info "still at work";
      Ok ())
  in
  check_log
    (List.hd (String.split_on_char '\n' too_slow))
    "Too slow: work: cancelled after 30s";
  check_log too_slow "Failed: work (1 in a row, next try within 60s): it took longer than 30s";
  let endless = Schedule.every 1. ~name:"endless" ~time_limit:infinity Eio.Fiber.await_cancel in
  let stopped = log_of (fun () -> run_for world 1000. [ every 1. (fun () -> Ok ()); endless ]) in
  check_log stopped "Cancelling what did not end within 8s: endless";
  Alcotest.(check bool) "only that" false (contains stopped "work")

let a_cancellation_is_no_failure () =
  in_a_world @@ fun world ->
  let log fn = log_of (fun () -> cancelled_at_work world fn) in
  Alcotest.(check string) "nothing to say" "" (log Eio.Fiber.await_cancel);
  Alcotest.(check string) "whatever the function makes of it" ""
    (log (fun () -> try Eio.Fiber.await_cancel () with exn -> Error (Printexc.to_string exn)));
  let on_the_way = log (fun () -> Fun.protect Eio.Fiber.await_cancel ~finally:(fun () -> raise Exit)) in
  check_log on_the_way "Failed while it was cancelled: work: Fun.Finally_raised";
  Alcotest.(check bool) "no next try" false (contains on_the_way "next try")

(* {1 The rest} *)

let mistakes () =
  let refused why make =
    Alcotest.check_raises why (Invalid_argument why) (fun () ->
      ignore (make (fun () -> Ok ()) : Schedule.work))
  in
  List.iter
    (fun pause -> refused "Schedule.every: the pause must be a number above 0" (every pause))
    [ 0.; -1.; nan; infinity ];
  List.iter
    (fun time_limit -> refused "Schedule: time_limit must be above 0" (every ~time_limit 1.))
    [ 0.; -1.; nan ];
  let daily ?(at = (0, 0)) ?(utc_offset = 0.) () =
    Schedule.daily ~at ~utc_offset ~name:"work" ~time_limit:1.
  in
  List.iter
    (fun at -> refused "Schedule.daily: at must be from (0, 0) to (23, 59)" (daily ~at ()))
    [ (24, 0); (-1, 0); (0, 60); (0, -1) ];
  List.iter
    (fun utc_offset ->
      refused "Schedule.daily: utc_offset must be from -12 to 14 hours" (daily ~utc_offset ()))
    [ 540.; 14.25; -12.25; nan ]

(* With the clocks of the computer. A run says in which domain it is, and what SIGTERM
   does. *)
let in_another_domain () =
  Eio_main.run @@ fun env ->
  let stop, set_stop = Eio.Promise.create () in
  let found, set_found = Eio.Promise.create () in
  let run_there () =
    let domain = Domain.self () in
    let look () =
      let handler = Sys.signal Sys.sigterm Sys.Signal_default in
      ignore (Eio.Promise.try_resolve set_found (Domain.self () = domain, handler) : bool);
      Ok ()
    in
    Schedule.run ~stop ~env [ every 0.001 look ]
  in
  Eio.Fiber.both
    (fun () -> Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) run_there)
    (fun () ->
      let same_domain, handler = Eio.Promise.await found in
      Alcotest.(check bool) "the domain of the caller" true same_domain;
      Alcotest.(check bool) "the signals are left alone" true (handler = Sys.Signal_default);
      Eio.Promise.resolve set_stop ())

let () =
  let case name test = Alcotest.test_case name `Quick test in
  Alcotest.run "Schedule"
    [
      ( "every",
        [
          case "the pause" the_pause;
          case "the first run" the_first_run;
          case "failures" failures;
          case "the time limit" the_time_limit;
          case "one at a time" one_at_a_time;
          case "each for itself" each_for_itself;
        ] );
      ( "daily",
        [
          case "the time of the day" the_time_of_the_day;
          case "a time during a run" a_time_during_a_run;
          case "a bad day" a_bad_day;
          case "somebody sets the clock" somebody_sets_the_clock;
        ] );
      ( "the end",
        [
          case "stopping" stopping;
          case "the signals" the_signals;
          case "a cancellation is no failure" a_cancellation_is_no_failure;
        ] );
      ( "the rest",
        [
          case "what the log says" what_the_log_says;
          case "mistakes" mistakes;
          case "in another domain" in_another_domain;
        ] );
    ]
