module H = Kirin.Health

let sleep = Kirin.Time_compat.sleep

(* [fn ~now ask], where [ask path] is a request to a server. The clock moves on when
   everybody waits. *)
let with_server fn =
  Eio_mock.Backend.run_full @@ fun env ->
  let clock = (Eio.Stdenv.clock env :> float Eio.Time.clock_ty Eio.Resource.t) in
  Kirin.Time_compat.set_clock clock;
  Fun.protect ~finally:Kirin.Time_compat.clear_clock @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  let never, _ = Eio.Promise.create () in
  let server =
    { Kirin.Request.leaving = never; stopping = never; background = Eio.Fiber.fork ~sw }
  in
  fn ~now:(fun () -> Eio.Time.now clock) (fun path -> Kirin.Request.make `GET path ~server)

let healthy () = H.Healthy
let degraded () = H.Degraded "one of two disks is gone"
let unhealthy () = H.Unhealthy "no disk"

let get health ask path =
  let response = Kirin.router (H.routes health) (ask path) in
  Alcotest.(check (option string)) (path ^ " is not kept") (Some "no-store")
    (Kirin.Response.header "cache-control" response);
  (Kirin.Response.status_code response, Kirin.Response.body_to_string response)

let answer = Alcotest.(pair int string)

let health () =
  with_server @@ fun ~now:_ ask ->
  let check name checks expected =
    let health = H.create checks in
    Alcotest.check answer name expected (get health ask "/health");
    Alcotest.check answer (name ^ ", /healthz") expected (get health ask "/healthz")
  in
  let is_healthy = {|{"status":"healthy","error":null}|} in
  let is_degraded = {|{"status":"degraded","error":"one of two disks is gone"}|} in
  let is_unhealthy = {|{"status":"unhealthy","error":"no disk"}|} in
  let body = Printf.sprintf {|{"status":%S,"uptime":0.0,"details":{%s}}|} in
  check "no checks" [] (200, body "healthy" "");
  check "healthy"
    [ ("disks", healthy); ("cpu", healthy) ]
    (200, body "healthy" (Printf.sprintf {|"disks":%s,"cpu":%s|} is_healthy is_healthy));
  check "degraded"
    [ ("cpu", healthy); ("disks", degraded) ]
    (200, body "degraded" (Printf.sprintf {|"cpu":%s,"disks":%s|} is_healthy is_degraded));
  check "the worst one counts"
    [ ("a", degraded); ("b", unhealthy); ("c", healthy) ]
    ( 503,
      body "unhealthy"
        (Printf.sprintf {|"a":%s,"b":%s,"c":%s|} is_degraded is_unhealthy is_healthy) )

let uptime () =
  with_server @@ fun ~now:_ ask ->
  let health = H.create [] in
  sleep 90.;
  Alcotest.check answer "since the start"
    (200, {|{"status":"healthy","uptime":90.0,"details":{}}|})
    (get health ask "/health")

let build () =
  with_server @@ fun ~now:_ ask ->
  let health = H.create [] ~build:[ ("version", "1.4.2"); ("commit", "b1946ac") ] in
  Alcotest.check answer "which version it is"
    ( 200,
      {|{"status":"healthy","build":{"version":"1.4.2","commit":"b1946ac"},"uptime":0.0,"details":{}}|} )
    (get health ask "/health")

let show = function
  | H.Healthy -> "healthy"
  | Degraded why -> "degraded: " ^ why
  | Unhealthy why -> "unhealthy: " ^ why

let results health request =
  List.map (fun (check, status) -> (check, show status)) (snd (H.check health request))

let same_results name = Alcotest.(check (list (pair string string))) name
let check_results name health ask expected = same_results name expected (results health (ask "/"))

(* Its text could hold a password, and anybody may ask. *)
let failing_check () =
  with_server @@ fun ~now:_ ask ->
  let health = H.create [ ("db", fun () -> failwith "secret"); ("disks", healthy) ] in
  check_results "the others are asked too" health ask
    [ ("db", "unhealthy: the check failed"); ("disks", "healthy") ];
  let cancelled () = raise (Eio.Cancel.Cancelled (Failure "somebody else")) in
  check_results "awaiting work that was stopped"
    (H.create [ ("job", cancelled) ]) ask
    [ ("job", "unhealthy: the check failed") ]

let late = "unhealthy: no answer within 0.5s"

let late_checks () =
  with_server @@ fun ~now ask ->
  let was_cancelled = ref 0 in
  let endless () =
    Fun.protect Eio.Fiber.await_cancel ~finally:(fun () -> incr was_cancelled)
  in
  check_results "all at the same time"
    (H.create
       [ ("a", endless); ("b", endless); ("quick", fun () -> sleep 0.4; H.Healthy);
         ("slow", fun () -> sleep 0.6; H.Healthy) ])
    ask
    [ ("a", late); ("b", late); ("quick", "healthy"); ("slow", late) ];
  Alcotest.(check (float 1e-9)) "when" 0.5 (now ());
  Eio.Fiber.yield ();
  Alcotest.(check int) "they were cancelled" 2 !was_cancelled;
  check_results "another limit"
    (H.create ~within:3. [ ("slow", fun () -> sleep 2.; H.Healthy) ])
    ask
    [ ("slow", "healthy") ]

(* Like a statement that the database does not answer. *)
let check_that_goes_on () =
  with_server @@ fun ~now ask ->
  let begun = ref 0 in
  let health =
    H.create
      [ ("db", fun () -> incr begun; Eio.Cancel.protect (fun () -> sleep 5.); H.Healthy) ]
  in
  let is_late name after =
    check_results name health ask [ ("db", late) ];
    Alcotest.(check (float 1e-9)) (name ^ ": when") after (now ())
  in
  is_late "nobody waits for its end" 0.5;
  is_late "everybody knows now" 0.5;
  sleep 1.;
  is_late "also later" 1.5;
  Alcotest.(check int) "it was begun once" 1 !begun;
  sleep 3.6;
  is_late "when it has ended, it is asked again" 5.6;
  Alcotest.(check int) "begun again" 2 !begun

let questions_at_the_same_time () =
  with_server @@ fun ~now ask ->
  let begun = ref 0 in
  let health = H.create [ ("db", fun () -> incr begun; sleep 0.4; H.Healthy) ] in
  let ask_after seconds =
    sleep seconds;
    check_results "the answer" health ask [ ("db", "healthy") ];
    now ()
  in
  Alcotest.(check (list (float 1e-9))) "when" [ 0.4; 0.4; 0.9 ]
    (Eio.Fiber.List.map ask_after [ 0.; 0.3; 0.5 ]);
  Alcotest.(check int) "how often it was asked" 2 !begun

(* The client has not waited. *)
let cancelled_question () =
  with_server @@ fun ~now ask ->
  let health = H.create [ ("slow", fun () -> sleep 0.4; H.Healthy) ] in
  let result =
    Eio.Fiber.first
      (fun () -> ignore (H.check health (ask "/")); "a result")
      (fun () -> sleep 0.1; "cancelled")
  in
  Alcotest.(check string) "no result" "cancelled" result;
  check_results "the next one gets it" health ask [ ("slow", "healthy") ];
  Alcotest.(check (float 1e-9)) "when" 0.4 (now ())

(* What a server does that has cancelled everything: it begins nothing more. *)
let server_that_has_stopped () =
  with_server @@ fun ~now:_ ask ->
  let health = H.create [ ("db", healthy) ] in
  let never, _ = Eio.Promise.create () in
  let server = { Kirin.Request.leaving = never; stopping = never; background = ignore } in
  same_results "no answer from the check" [ ("db", "unhealthy: the server has stopped") ]
    (results health (Kirin.Request.make `GET "/" ~server));
  check_results "another server" health ask [ ("db", "healthy") ]

(* A request without a server, as tests make them. *)
let without_a_server () =
  with_server @@ fun ~now _ ->
  let health = H.create [ ("a", healthy); ("b", Eio.Fiber.await_cancel) ] in
  same_results "all the same" [ ("a", "healthy"); ("b", late) ]
    (results health (Kirin.Request.make `GET "/"));
  Alcotest.(check (float 1e-9)) "when" 0.5 (now ())

let ready () =
  with_server @@ fun ~now:_ ask ->
  let asked = ref 0 and status = ref H.Healthy in
  let health = H.create [ ("db", fun () -> incr asked; !status) ] in
  let check name expected =
    Alcotest.check answer name expected (get health ask "/ready");
    Alcotest.check answer (name ^ ", /readyz") expected (get health ask "/readyz")
  in
  let ready = (200, {|{"status":"ready"}|}) in
  check "ready" ready;
  status := H.Degraded "slow";
  check "degraded" ready;
  status := H.Unhealthy "gone";
  check "unhealthy" (503, {|{"status":"not_ready","reason":"unhealthy"}|});
  let before = !asked in
  H.set_ready health false;
  check "held back" (503, {|{"status":"not_ready","reason":"held_back"}|});
  let stopping, stop = Eio.Promise.create () in
  let server = { Kirin.Request.leaving = stopping; stopping; background = (fun fn -> fn ()) } in
  let of_a_server = Kirin.Request.make `GET "/ready" ~server in
  let is_ready request = H.ready health request in
  Alcotest.(check bool) "a server that goes on" true (is_ready of_a_server = Error H.Held_back);
  Eio.Promise.resolve stop ();
  Alcotest.(check bool) "the server stops" true (is_ready of_a_server = Error H.Leaving);
  Alcotest.(check int) "nobody was asked" before !asked;
  Alcotest.check answer "alive all the same" (200, {|{"status":"alive"}|}) (get health ask "/live");
  Alcotest.check answer "alive, /livez" (200, {|{"status":"alive"}|}) (get health ask "/livez");
  H.set_ready health true;
  status := H.Healthy;
  check "ready again" ready;
  Alcotest.(check bool) "but that server stops" true (is_ready of_a_server = Error H.Leaving)

(* The load balancer and all clients have one address here, as they do when the program
   does not name its proxies. *)
let probes_next_to_a_limit () =
  with_server @@ fun ~now:_ ask ->
  let health = H.create [ ("database", healthy) ] in
  let routes = [ Kirin.get "/" (fun _ -> Kirin.text "home") ] in
  (* As in API.md, "Health" *)
  let app =
    Kirin.router
      (Kirin.Health.routes health
       @ Kirin.through
           [ Kirin.hosts [ "example.com" ]; Kirin.rate_limit 300 ~per:60. ]
           routes)
  in
  let get host path = app (Kirin.Request.sent_by ~host (ask path)) in
  let status host path = Kirin.Response.status_code (get host path) in
  let is_well what =
    List.iter
      (fun path -> Alcotest.(check int) (path ^ ", " ^ what) 200 (status "10.0.0.5:8000" path))
      [ "/live"; "/ready"; "/health" ]
  in
  for _ = 1 to 101 do is_well "again and again" done;
  Alcotest.(check int) "another host" 421 (status "attacker.example" "/");
  Alcotest.(check int) "a path without a route" 404 (status "attacker.example" "/nothing");
  let left () = Kirin.Response.header "x-ratelimit-remaining" (get "example.com" "/") in
  Alcotest.(check (option string)) "the first one that counts" (Some "299") (left ());
  for _ = 1 to 299 do ignore (left () : string option) done;
  Alcotest.(check int) "nothing is left" 429 (status "example.com" "/");
  is_well "when nothing is left"

let names () =
  let refused what create =
    match create () with
    | (_ : H.t) -> Alcotest.failf "two %s have the same name" what
    | exception Invalid_argument _ -> ()
  in
  refused "checks" (fun () ->
    H.create [ ("db", healthy); ("disks", healthy); ("db", unhealthy) ]);
  refused "parts of build" (fun () ->
    H.create [] ~build:[ ("version", "1.4.2"); ("version", "1.4.3") ])

let () =
  let case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "Health"
    [
      ( "health",
        [
          case "health" health;
          case "uptime" uptime;
          case "build" build;
          case "a check that fails" failing_check;
          case "checks that are late" late_checks;
          case "a check that goes on" check_that_goes_on;
          case "questions at the same time" questions_at_the_same_time;
          case "a question that is cancelled" cancelled_question;
          case "a server that has stopped" server_that_has_stopped;
          case "without a server" without_a_server;
          case "ready and alive" ready;
          case "next to a limit" probes_next_to_a_limit;
          case "names" names;
        ] );
    ]
