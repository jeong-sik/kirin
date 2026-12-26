module H = Kirin.Health

let sleep = Kirin.Time_compat.sleep

(* [fn now]. The clock moves on when everybody waits. *)
let with_clock fn =
  Eio_mock.Backend.run_full @@ fun env ->
  let clock = (Eio.Stdenv.clock env :> float Eio.Time.clock_ty Eio.Resource.t) in
  Kirin.Time_compat.set_clock clock;
  Fun.protect ~finally:Kirin.Time_compat.clear_clock (fun () ->
    fn (fun () -> Eio.Time.now clock))

let healthy () = H.Healthy
let degraded () = H.Degraded "one of two disks is gone"
let unhealthy () = H.Unhealthy "no disk"

let get health path =
  let response = Kirin.router (H.routes health) (Kirin.Request.make `GET path) in
  Alcotest.(check (option string)) (path ^ " is not kept") (Some "no-store")
    (Kirin.Response.header "cache-control" response);
  (Kirin.Response.status_code response, Kirin.Response.body_to_string response)

let answer = Alcotest.(pair int string)

let health () =
  with_clock @@ fun _ ->
  let check name checks expected =
    let health = H.create checks in
    Alcotest.check answer name expected (get health "/health");
    Alcotest.check answer (name ^ ", /healthz") expected (get health "/healthz")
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
  with_clock @@ fun _ ->
  let health = H.create [] in
  sleep 90.;
  Alcotest.check answer "since the start"
    (200, {|{"status":"healthy","uptime":90.0,"details":{}}|})
    (get health "/health")

let show = function
  | H.Healthy -> "healthy"
  | Degraded why -> "degraded: " ^ why
  | Unhealthy why -> "unhealthy: " ^ why

let check_results name health expected =
  Alcotest.(check (list (pair string string))) name expected
    (List.map (fun (check, status) -> (check, show status)) (snd (H.check health)))

(* Its text could hold a password, and anybody may ask. *)
let failing_check () =
  with_clock @@ fun _ ->
  let health = H.create [ ("db", fun () -> failwith "secret"); ("disks", healthy) ] in
  check_results "the others are asked too" health
    [ ("db", "unhealthy: the check failed"); ("disks", "healthy") ];
  let cancelled () = raise (Eio.Cancel.Cancelled (Failure "somebody else")) in
  check_results "awaiting work that was stopped"
    (H.create [ ("job", cancelled) ])
    [ ("job", "unhealthy: the check failed") ]

let late_checks () =
  with_clock @@ fun now ->
  let was_cancelled = ref 0 in
  let endless () =
    Fun.protect Eio.Fiber.await_cancel ~finally:(fun () -> incr was_cancelled)
  in
  let late = "unhealthy: no answer within 0.5s" in
  check_results "all at the same time"
    (H.create
       [ ("a", endless); ("b", endless); ("quick", fun () -> sleep 0.4; H.Healthy);
         ("slow", fun () -> sleep 0.6; H.Healthy) ])
    [ ("a", late); ("b", late); ("quick", "healthy"); ("slow", late) ];
  Alcotest.(check (float 1e-9)) "when" 0.5 (now ());
  Alcotest.(check int) "they were cancelled" 2 !was_cancelled;
  (* A statement that the database does not answer. *)
  let before = now () in
  check_results "one that cannot be cancelled"
    (H.create [ ("db", fun () -> Eio.Cancel.protect (fun () -> sleep 5.); H.Healthy) ])
    [ ("db", late) ];
  Alcotest.(check (float 1e-9)) "nobody waits for it" 0.5 (now () -. before);
  check_results "another limit"
    (H.create ~within:3. [ ("slow", fun () -> sleep 2.; H.Healthy) ])
    [ ("slow", "healthy") ]

(* The client has not waited. *)
let cancelled_question () =
  with_clock @@ fun _ ->
  let health = H.create [ ("slow", fun () -> sleep 0.4; H.Healthy) ] in
  let result =
    Eio.Fiber.first
      (fun () -> ignore (H.check health); "a result")
      (fun () -> sleep 0.1; "cancelled")
  in
  Alcotest.(check string) "no result" "cancelled" result

let ready () =
  with_clock @@ fun _ ->
  let asked = ref 0 and status = ref H.Healthy in
  let health = H.create [ ("db", fun () -> incr asked; !status) ] in
  let check name expected =
    Alcotest.check answer name expected (get health "/ready");
    Alcotest.check answer (name ^ ", /readyz") expected (get health "/readyz")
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
  Alcotest.check answer "alive all the same" (200, {|{"status":"alive"}|}) (get health "/live");
  Alcotest.check answer "alive, /livez" (200, {|{"status":"alive"}|}) (get health "/livez");
  H.set_ready health true;
  status := H.Healthy;
  check "ready again" ready;
  Alcotest.(check bool) "but that server stops" true (is_ready of_a_server = Error H.Leaving)

let names () =
  match H.create [ ("db", healthy); ("disks", healthy); ("db", unhealthy) ] with
  | (_ : H.t) -> Alcotest.fail "two checks have the same name"
  | exception Invalid_argument _ -> ()

let () =
  let case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "Health"
    [
      ( "health",
        [
          case "health" health;
          case "uptime" uptime;
          case "a check that fails" failing_check;
          case "checks that are late" late_checks;
          case "a question that is cancelled" cancelled_question;
          case "ready and alive" ready;
          case "names" names;
        ] );
    ]
