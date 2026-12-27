(* Servers that stop while the test goes on. *)

module T = Kirin_testing
module Client = Kirin_client

let home = "http://localhost"
let check_texts = Alcotest.(check (list string))
let sleep = Kirin.Time_compat.sleep

(* How long it takes to stop the server. *)
let seconds_to_stop t origin =
  let before = T.now t in
  T.stop t origin;
  T.now t -. before

(* A limit of the server ends up to a fifth of a second late. *)
let check_seconds name expected seconds =
  if seconds < expected -. 0.001 || seconds > expected +. 0.5 then
    Alcotest.failf "%s: %.3f s instead of %g s" name seconds expected

let meanwhile t fn = Eio.Fiber.fork_promise ~sw:(T.switch t) fn

let requests_are_finished () =
  T.run @@ fun t ->
  let log = ref [] in
  let note text = log := !log @ [ text ] in
  let slow req =
    Kirin.Request.background req (fun () -> sleep 5.; note "the mail is sent");
    sleep 3.;
    note "the page is ready";
    Kirin.text "a page"
  in
  T.serve t home slow;
  let answer = meanwhile t (fun () -> T.ok (Client.get (T.client t) home)) in
  T.sleep t 1.;
  check_seconds "until the last one is done" 4. (seconds_to_stop t home);
  check_texts "both" [ "the page is ready"; "the mail is sent" ] !log;
  Alcotest.(check string) "the client has got it" "a page" (Eio.Promise.await_exn answer).body

let not_for_ever () =
  T.run @@ fun t ->
  let was_cancelled = ref false in
  let slow _req =
    match sleep 20. with
    | () -> Kirin.text "too late"
    | exception (Eio.Cancel.Cancelled _ as exn) ->
      was_cancelled := true;
      raise exn
  in
  T.serve t home slow ~config:{ Kirin.Server.default_config with grace = 2.; on_finished = ignore };
  let answer = meanwhile t (fun () -> Client.get (T.client t) home) in
  T.sleep t 1.;
  check_seconds "the grace of the config" 2. (seconds_to_stop t home);
  Alcotest.(check bool) "the handler was cancelled" true !was_cancelled;
  match Eio.Promise.await_exn answer with
  | Error { reason = Connection_lost; sent = true } -> ()
  | Error error -> Alcotest.fail (Client.Error.to_string error)
  | Ok response -> Alcotest.failf "a response: %s" response.body

let texts_of (response : Client.Body.t Client.response) =
  let texts = ref [] in
  Client.Events.iter
    (fun (event : Client.Events.event) -> texts := !texts @ [ event.data ])
    (Client.Events.of_body response.body);
  !texts

(* A load balancer has the time to look for another server. *)
let with_a_notice () =
  T.run @@ fun t ->
  let config = { Kirin.Server.default_config with notice = 5.; on_finished = ignore } in
  let hello _req = Kirin.text "hello" in
  let health = Kirin.Health.routes (Kirin.Health.create []) in
  T.serve t home ~config (Kirin.router (Kirin.get "/" hello :: health));
  (* Each time it is a new client. *)
  let status path =
    match Client.get (T.client t) (home ^ path) with
    | Ok { status; _ } -> Http.Status.to_int status
    | Error { reason = Cannot_connect _; _ } -> 0
    | Error error -> Alcotest.fail (Client.Error.to_string error)
  in
  let check_status name expected path = Alcotest.(check int) name expected (status path) in
  check_status "it is ready" 200 "/ready";
  let seconds = meanwhile t (fun () -> seconds_to_stop t home) in
  T.sleep t 4.9;
  check_status "it is not ready" 503 "/ready";
  check_status "but goes on" 200 "/";
  (match T.stop t home with
   | () -> Alcotest.fail "it was told already"
   | exception Invalid_argument _ -> ());
  (match T.serve t home hello with
   | () -> Alcotest.fail "its place is taken"
   | exception Invalid_argument _ -> ());
  T.sleep t 0.2;
  check_status "it is gone" 0 "/";
  check_seconds "and has stopped" 5. (Eio.Promise.await_exn seconds);
  T.serve t home hello;
  check_status "there is room for a new one" 200 "/"

(* They would go on for ever. *)
let streams_end () =
  T.run @@ fun t ->
  let hub = Kirin.Hub.create () in
  let events req =
    Kirin.Sse.follow hub req
      ~snapshot:(fun () -> [ Kirin.Sse.data "how it is" ])
      ~event:(fun text -> Some (Kirin.Sse.data text))
  in
  let chat req = Kirin.Websocket.(upgrade req (fun ws -> iter ignore ws)) in
  T.serve t home (Kirin.router [ Kirin.get "/events" events; Kirin.get "/chat" chat ]);
  let got =
    meanwhile t (fun () ->
      T.ok (Client.with_response (T.client t) `GET (home ^ "/events") texts_of))
  in
  let ws = T.Websocket.connect t "ws://localhost/chat" in
  T.sleep t 60.;
  Kirin.Hub.publish hub "what is new";
  T.sleep t 60.;
  check_seconds "at once" 0. (seconds_to_stop t home);
  check_texts "the events" [ "how it is"; "what is new" ] (Eio.Promise.await_exn got);
  Alcotest.(check (pair int string)) "the page hears it" (1001, "") (T.Websocket.closed ws)

let again () =
  T.run @@ fun t ->
  let says text _req = Kirin.text text in
  let client = T.client t in
  let body origin = (T.ok (Client.get client origin)).body in
  T.serve t home (says "the first one");
  T.serve t "http://other.example" (says "somebody else");
  Alcotest.(check string) "before" "the first one" (body home);
  T.stop t home;
  (match Client.get client home with
   | Error { reason = Cannot_connect _; _ } -> ()
   | Error error -> Alcotest.fail (Client.Error.to_string error)
   | Ok _ -> Alcotest.fail "there is no server");
  Alcotest.(check string) "the other one goes on" "somebody else" (body "http://other.example");
  T.serve t home (says "the second one");
  Alcotest.(check string) "a new one" "the second one" (body home)

(* Who waits for a place when the server stops does not get one. *)
let nobody_waits () =
  T.run @@ fun t ->
  let config = { Kirin.Server.default_config with max_connections = 1; on_finished = ignore } in
  T.serve t home ~config (fun _ -> Kirin.text "hello");
  let first = T.Connection.connect t home and second = T.Connection.connect t home in
  T.Connection.send second "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n";
  T.sleep t 1.;
  Alcotest.(check string) "the second one has to wait" "" (T.Connection.received second);
  T.stop t home;
  Alcotest.(check bool) "the first one is closed" true (T.Connection.is_closed first);
  Alcotest.(check bool) "and the second one" true (T.Connection.is_closed second);
  Alcotest.(check string) "without an answer" "" (T.Connection.received second)

(* As after a signal: the server goes on with it when nobody waits for the end any more. *)
let nobody_wants_to_know () =
  let check notice =
    T.run @@ fun t ->
    let config = { Kirin.Server.default_config with notice; on_finished = ignore } in
    T.serve t home ~config (fun _ -> sleep 3.; Kirin.text "a page");
    let client = T.client t in
    let answer = meanwhile t (fun () -> T.ok (Client.get client home)) in
    T.sleep t 1.;
    Eio.Fiber.first (fun () -> T.stop t home) (fun () -> T.sleep t 1.);
    Alcotest.(check string) "it finishes the request" "a page" (Eio.Promise.await_exn answer).body;
    T.sleep t notice;
    match Client.get client home with
    | Error { reason = Cannot_connect _; _ } -> ()
    | Error error -> Alcotest.fail (Client.Error.to_string error)
    | Ok _ -> Alcotest.failf "there is a server %g seconds later" notice
  in
  check 0.;
  check 10.

(* However far a client has come when the server stops, it does not wait in vain. *)
let in_the_middle () =
  let bank = "https://bank.example" in
  let check kind serve =
    let stop_after steps =
      T.run @@ fun t ->
      serve t bank;
      let client = T.client t and before = T.now t in
      let answer = meanwhile t (fun () -> Client.get client bank) in
      for _ = 1 to steps do
        Eio.Fiber.yield ()
      done;
      T.stop t bank;
      let result = Eio.Promise.await_exn answer in
      check_seconds (Printf.sprintf "%s, after %d steps" kind steps) 0. (T.now t -. before);
      Result.is_ok result
    in
    let steps = 200 in
    let results = List.init steps stop_after in
    Alcotest.(check bool) (kind ^ ": the first one was too late") false (List.hd results);
    Alcotest.(check bool) (kind ^ ": the last one was not") true (List.nth results (steps - 1))
  in
  check "a handler" (fun t origin -> T.serve t origin (fun _ -> Kirin.text "hello"));
  check "by hand" (fun t origin ->
    T.serve_by_hand t origin
      (Eio.Flow.copy_string "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nhello"))

let tests =
  [
    "requests are finished", `Quick, requests_are_finished;
    "but not for ever", `Quick, not_for_ever;
    "a notice", `Quick, with_a_notice;
    "streams end", `Quick, streams_end;
    "a new server", `Quick, again;
    "who has waited", `Quick, nobody_waits;
    "nobody wants to know", `Quick, nobody_wants_to_know;
    "in the middle", `Quick, in_the_middle;
  ]
