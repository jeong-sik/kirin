(* When the client uses a connection again, and what is left of it. *)

open Scripted_server

let get ?(url = url) client = Client.get client url

let post client =
  Client.post client url ~body:{ content_type = "text/plain"; bytes = "do it" }

(* {1 A connection is used again} *)

let used_again () =
  run (always hello) @@ fun client server ->
  for _ = 1 to 3 do check_hello "a request" (get client) done;
  check_int "one connection" 1 (count server);
  check_int "for three requests" 3 (count_requests (first_connection server))

(* The server is done with the connection, or nobody can say where the next response
   begins. The client says that it leaves. *)
let not_used_again () =
  let finishing text c =
    ignore (read_request c);
    send c text;
    finish c
  in
  List.iter
    (fun (name, script) ->
      run script @@ fun client server ->
      check_hello name (get client);
      settle ();
      Alcotest.(check (option (float 0.001))) (name ^ ": a goodbye") (Some 0.)
        (first_connection server).goodbye_at;
      check_hello name (get client);
      check_int name 2 (count server))
    [
      "Connection: close", always (response ~headers:[ "Connection", "close" ] "hello");
      "HTTP/1.0", always "HTTP/1.0 200 OK\r\nContent-Length: 5\r\n\r\nhello";
      "bytes after the response", always (hello ^ "HTTP/1.1 200 OK\r\n");
      "a body without a length", finishing "HTTP/1.1 200 OK\r\n\r\nhello";
      "no time left", always (response ~headers:[ "Keep-Alive", "timeout=1" ] "hello");
    ]

(* What a program does not read is no reason to open a new connection, if it is there
   anyway. Nobody waits for more. *)
let unread_rest () =
  let ignore_body client =
    match Client.with_response client `GET url ignore with
    | Ok () -> ()
    | Error e -> Alcotest.fail (Client.Error.to_string e)
  in
  run (always hello) (fun client server ->
    ignore_body client;
    ignore_body client;
    check_int "the rest is there" 1 (count server));
  let slow =
    serve (fun c _ ->
      send c "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nhe";
      c.sleep 1.;
      send c "llo")
  in
  run slow (fun client server ->
    ignore_body client;
    check_seconds "nobody waits for the rest" 0. (await_closed (first_connection server)));
  run (always (response (String.make 100_000 'x'))) (fun client server ->
    ignore_body client;
    check_seconds "nobody reads a long rest" 0. (await_closed (first_connection server)))

let idle_time () =
  let check name headers expected =
    run (always (response ~headers "hello")) @@ fun client server ->
    check_hello name (get client);
    let c = first_connection server in
    check_seconds name expected (await_closed c);
    Alcotest.(check (option (float 0.001))) (name ^ ": with a goodbye") (Some expected) c.goodbye_at
  in
  check "as long as the client likes" [] 30.;
  check "a second less than the server waits" [ "Keep-Alive", "timeout=5, max=100" ] 4.;
  check "the server would wait longer" [ "Keep-Alive", "max=100, Timeout=300" ] 30.;
  check "what is no number" [ "Keep-Alive", "timeout=soon" ] 30.

let endings =
  [
    "closed", finish; "reset", reset;
    "a response that nobody has asked for", (fun c -> send c "HTTP/1.1 408 Request Timeout\r\n\r\n");
  ]

(* The server may do so at any moment, and the client notices it at once. *)
let ended_while_idle () =
  List.iter
    (fun (name, ending) ->
      let script c =
        ignore (read_request c);
        send c hello;
        c.sleep 5.;
        ending c
      in
      run (in_turn [ script; always hello ]) @@ fun client server ->
      check_hello name (get client);
      check_seconds name 5. (await_closed (first_connection server));
      check_hello name (post client);
      check_int name 2 (count server))
    endings

(* No fiber runs between the end of the connection and the next request. *)
let ended_when_wanted () =
  List.iter
    (fun (name, ending) ->
      run (always hello) @@ fun client server ->
      check_hello name (get client);
      settle ();
      ending (first_connection server);
      check_hello name (post client);
      check_int name 2 (count server))
    endings

let one_for_each_origin () =
  let names = [ "server.test", [ "192.0.2.1" ]; "other.test", [ "192.0.2.1" ] ] in
  run ~names (always hello) @@ fun client server ->
  let urls =
    [ "http://server.test/"; "http://server.test:81/"; "http://other.test/"; "http://192.0.2.1/" ]
  in
  List.iter (fun url -> check_hello url (get client ~url)) (urls @ urls);
  check_int "a connection for each" (List.length urls) (count server)

(* A response takes a second, so [n] requests at once need [n] connections. *)
let slow_hello =
  serve (fun c _ ->
    c.sleep 1.;
    send c hello)

let at_once client n url = Eio.Fiber.all (List.init n (fun _ () -> check_hello url (get client ~url)))

let bounds () =
  run slow_hello (fun client server ->
    at_once client 10 url;
    settle ();
    check_int "all at once" 10 (count server);
    check_int "so many stay" 8 (count_open server));
  let host i = Printf.sprintf "host-%d.test" i in
  let names = List.init 9 (fun i -> host i, [ "192.0.2.1" ]) in
  run ~names slow_hello (fun client server ->
    for i = 0 to 8 do at_once client 8 ("http://" ^ host i ^ "/") done;
    settle ();
    check_int "eight for each" 72 (count server);
    check_int "so many stay in all" 64 (count_open server);
    let first_host = List.filteri (fun i _ -> i < 8) server.connections in
    Alcotest.(check bool) "the oldest give way" true (List.for_all is_closed first_host))

let the_last_one_first () =
  run slow_hello @@ fun client server ->
  Eio.Fiber.both
    (fun () -> check_hello "one" (get client))
    (fun () ->
      server.sleep 0.5;
      check_hello "another" (get client));
  check_hello "the next" (get client);
  Alcotest.(check (list int)) "requests on each" [ 1; 2 ] (List.map count_requests server.connections)

(* {1 A second try without asking} *)

let ends_without_an_answer c =
  ignore (read_request c);
  finish c

(* The first request is answered, and the second one goes over the same connection. *)
let then_ script c =
  ignore (read_request c);
  send c hello;
  script c

let every_method : Http.Method.t list =
  [ `GET; `HEAD; `OPTIONS; `TRACE; `PUT; `DELETE; `POST; `PATCH; `Other "SEARCH" ]

let second_try name ~script ~again =
  List.iter
    (fun meth ->
      let name = name ^ ": " ^ Http.Method.to_string meth in
      run (in_turn [ then_ script; always "HTTP/1.1 204 No Content\r\n\r\n" ]) @@ fun client server ->
      check_hello name (get client);
      let result = Client.request client meth url in
      if List.mem meth again then begin
        check_outcome name (Ok (204, "")) result;
        check_int name 2 (count server)
      end
      else begin
        check_outcome name (failed Connection_lost) result;
        check_int name 1 (count server)
      end)
    every_method

let idempotent : Http.Method.t list = [ `GET; `HEAD; `OPTIONS; `TRACE; `PUT; `DELETE ]

let second_tries () =
  second_try "it may have arrived" ~script:ends_without_an_answer ~again:idempotent;
  second_try "nothing has left" ~script:reset_by_next_write ~again:every_method;
  let begins_to_answer c =
    ignore (read_request c);
    send c "HTTP/1.1 200";
    finish c
  in
  second_try "the answer has begun" ~script:begins_to_answer ~again:[]

let no_third_try () =
  run ends_without_an_answer (fun client server ->
    check_outcome "on a new connection" (failed Connection_lost) (get client);
    check_int "there is no second try" 1 (count server));
  run (in_turn [ then_ ends_without_an_answer; ends_without_an_answer ]) (fun client server ->
    check_hello "the first request" (get client);
    check_outcome "after the second try" (failed Connection_lost) (get client);
    check_int "there is no third" 2 (count server))

(* Whether a server may have seen the request is what decides about the next step. *)
let what_was_sent () =
  let check name script call expected =
    let refused = ref false in
    let reach _ _ = if !refused then refuse () in
    run ~reach (then_ script) @@ fun client _ ->
    check_hello name (get client);
    refused := true;
    match call client with
    | Error { Client.Error.reason = Cannot_connect _; sent } ->
      Alcotest.(check bool) name expected sent
    | Error e -> Alcotest.fail (Client.Error.to_string e)
    | Ok (_ : string Client.response) -> Alcotest.fail "a response from nobody"
  in
  check "nothing" reset_by_next_write post false;
  check "maybe everything" ends_without_an_answer get true

(* {1 Cancellation} *)

(* With the name and the connection, a request waits in five places for a second. *)
let slow_in_every_way =
  serve (fun c _ ->
    c.sleep 1.;
    send c "HTTP/1.1 200 OK\r\nContent-";
    c.sleep 1.;
    send c "Length: 5\r\n\r\nhe";
    c.sleep 1.;
    send c "llo")

let a_second (t : t) _ = t.sleep 1.

let cancelled_at_any_time () =
  for half = 0 to 11 do
    run ~look_up:a_second ~reach:a_second slow_in_every_way @@ fun client server ->
    let after = 0.25 +. (0.5 *. float_of_int half) in
    let name = Printf.sprintf "after %.2f s" after in
    let cancelled =
      Eio.Fiber.first
        (fun () -> ignore (get client); false)
        (fun () -> server.sleep after; true)
    in
    settle ();
    Alcotest.(check bool) name (after < 5.) cancelled;
    if cancelled then check_int (name ^ ": nothing is left open") 0 (count_open server);
    let before = count server in
    check_hello (name ^ ": the next request") (get client);
    check_int (name ^ ": on its own connection") (if cancelled then before + 1 else before) (count server)
  done

(* The connection is there in the very moment in which nobody wants it any more. The
   cancellation comes one step of a fiber later each time. When the response was complete
   already, the connection may stay, but for the next request: that one opens another
   connection only if none was left. *)
let cancelled_when_it_is_there () =
  let left_after steps =
    let there, set_there = Eio.Promise.create () in
    run ~reach:(fun _ _ -> Eio.Promise.await there) (always hello) @@ fun client server ->
    Eio.Fiber.first
      (fun () -> ignore (get client))
      (fun () ->
        settle ();
        Eio.Promise.resolve set_there ();
        for _ = 1 to steps do Eio.Fiber.yield () done);
    settle ();
    let name = Printf.sprintf "%d steps later" steps in
    let left = count_open server and before = count server in
    check_hello (name ^ ": the next request") (get client);
    check_int (name ^ ": connections") (before + 1 - left) (count server);
    left
  in
  let left = List.sort_uniq Int.compare (List.init 41 left_after) in
  Alcotest.(check (list int)) "none is left, or one" [ 0; 1 ] left

let tests =
  [
    Alcotest.test_case "used again" `Quick used_again;
    Alcotest.test_case "not used again" `Quick not_used_again;
    Alcotest.test_case "a rest that nobody reads" `Quick unread_rest;
    Alcotest.test_case "how long it is idle" `Quick idle_time;
    Alcotest.test_case "it ends while it is idle" `Quick ended_while_idle;
    Alcotest.test_case "it ends when it is wanted" `Quick ended_when_wanted;
    Alcotest.test_case "one for each origin" `Quick one_for_each_origin;
    Alcotest.test_case "how many are idle" `Quick bounds;
    Alcotest.test_case "the last one is used first" `Quick the_last_one_first;
    Alcotest.test_case "a second try" `Quick second_tries;
    Alcotest.test_case "no third try" `Quick no_third_try;
    Alcotest.test_case "whether something was sent" `Quick what_was_sent;
    Alcotest.test_case "cancelled at any time" `Quick cancelled_at_any_time;
    Alcotest.test_case "cancelled when it is there" `Quick cancelled_when_it_is_there;
  ]
