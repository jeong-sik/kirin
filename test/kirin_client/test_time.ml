(* How long a request takes at most, and what happens when the client ends. *)

open Scripted_server

let limits = Client.Limits.default

(* The server thinks before it answers. *)
let after seconds text =
  serve (fun c _ ->
    c.sleep seconds;
    send c text)

(* One byte every ten seconds. *)
let trickle text =
  serve (fun c _ ->
    send c (Printf.sprintf "HTTP/1.1 200 OK\r\nContent-Length: %d\r\n\r\n" (String.length text));
    String.iter
      (fun byte ->
        c.sleep 10.;
        send c (String.make 1 byte))
      text)

let read client =
  Client.with_response client `GET url (fun (response : Client.Body.t Client.response) ->
    { response with body = Client.Body.to_string response.body })

let whole () =
  let timed_out = failed (Timed_out Whole) in
  run (after 19. hello) (fun client _ ->
    check_outcome "in time" (Ok (200, "hello")) (Client.get client url));
  run (after 100. hello) (fun client server ->
    check_outcome "no answer" timed_out (Client.get client url);
    check_limit "no answer" 20. (server.now ());
    settle ();
    check_int "the connection is closed" 0 (count_open server));
  run (after 100. hello) (fun client server ->
    check_outcome "no answer for a function" timed_out (read client);
    check_limit "no answer for a function" 20. (server.now ()));
  run (trickle "hello") (fun client server ->
    check_outcome "a slow body" timed_out (Client.get client url);
    check_limit "a slow body" 20. (server.now ()))

let whose_limits () =
  let limits whole = { limits with whole } in
  run ~limits:(limits 5.) (after 7. hello) @@ fun client server ->
  check_outcome "those of the client" (failed (Timed_out Whole)) (Client.get client url);
  check_limit "those of the client" 5. (server.now ());
  check_outcome "those of the request" (Ok (200, "hello"))
    (Client.get client url ~limits:(limits 10.));
  let before = server.now () in
  check_outcome "a short one" (failed (Timed_out Whole))
    (Client.get client url ~limits:(limits 0.5));
  check_limit "a short one" 0.5 (server.now () -. before) ~late:0.1

let no_limit () =
  let forever = { limits with connect = infinity; silence = infinity; whole = infinity } in
  let day = 86_400. in
  run ~limits:forever (after day hello) @@ fun client server ->
  check_outcome "a day later" (Ok (200, "hello")) (Client.get client url);
  check_seconds "a day later" day (server.now ())

(* For a function that reads the body, it may take as long as it likes when it goes on. *)
let silence () =
  let long = String.make 100 'x' in
  run (trickle long) (fun client server ->
    check_outcome "never silent" (Ok (200, long)) (read client);
    check_seconds "never silent" 1000. (server.now ()));
  let stops c =
    ignore (read_request c);
    send c "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nhe";
    c.sleep 10.;
    send c "l"
  in
  run stops (fun client server ->
    check_outcome "silent" (failed (Timed_out Silence)) (read client);
    check_limit "silent" 70. (server.now ()))

let takes_a_part c = take_only c 1000
let post ?limits ?(url = url) ~length client =
  Client.post client url ?limits ~body:{ content_type = "a/b"; bytes = String.make length 'x' }

(* The server has taken a part of the request, and reads no more. *)
let request_is_not_taken () =
  run takes_a_part (fun client server ->
    check_outcome "the whole ends first" (failed (Timed_out Whole)) (post client ~length:100_000);
    check_limit "the whole ends first" 20. (server.now ()));
  let limits = { limits with whole = infinity } in
  run takes_a_part (fun client server ->
    check_outcome "silence" (failed (Timed_out Silence)) (post client ~length:100_000 ~limits);
    check_limit "silence" 60. (server.now ()));
  (* TLS encrypts all of this at once, and keeps what it could not pass on. *)
  let with_tls c =
    takes_a_part c;
    Test_https.with_tls ignore c
  in
  Test_https.run with_tls (fun client server ->
    check_outcome "silence with TLS" (failed (Timed_out Silence))
      (post client ~url:Test_https.url ~length:30_000 ~limits);
    check_limit "silence with TLS" 60. (server.now ()))

let ten_mebibytes () =
  let limit = 10 * 1024 * 1024 in
  let too_long c =
    ignore (read_request c);
    send c (Printf.sprintf "HTTP/1.1 200 OK\r\nContent-Length: %d\r\n\r\n" (limit + 1))
  in
  run too_long @@ fun client _ ->
  check_outcome "one byte too long" (failed (Too_large { limit })) (Client.get client url)

(* {1 The end of the client} *)

let client_ends () =
  run (after 10. hello) @@ fun _ server ->
  Eio.Switch.run @@ fun sw ->
  let client, running =
    Eio.Switch.run (fun client_sw ->
      let client = server.new_client ~sw:client_sw in
      check_outcome "a request before" (Ok (200, "hello")) (Client.get client url);
      let running = Eio.Fiber.fork_promise ~sw (fun () -> Client.get client url) in
      server.sleep 1.;
      client, running)
  in
  check_seconds "nobody waits for the answer" 11. (server.now ());
  check_outcome "the request that was running" (failed Client_closed)
    (Eio.Promise.await_exn running);
  check_int "nothing is left open" 0 (count_open server);
  check_outcome "a request after that" (failed ~sent:false Client_closed) (Client.get client url)

(* The connection breaks in the same moment. *)
let client_ends_while_it_sends () =
  run ~client_end:breaking takes_a_part @@ fun _ server ->
  check_outcome "the request" (failed Client_closed)
    (when_the_client_ends server ~after:1. (fun client -> post client ~length:100_000));
  check_seconds "nobody waits" 1. (server.now ());
  check_int "nothing is left open" 0 (count_open server)

let client_ends_while_idle () =
  run (always hello) @@ fun _ server ->
  Eio.Switch.run (fun sw ->
    let client = server.new_client ~sw in
    check_outcome "a request" (Ok (200, "hello")) (Client.get client url);
    check_int "its connection stays" 1 (count_open server));
  check_seconds "nobody waits" 0. (server.now ());
  check_int "nothing is left open" 0 (count_open server)

let tests =
  [
    Alcotest.test_case "the whole" `Quick whole;
    Alcotest.test_case "limits of a request" `Quick whose_limits;
    Alcotest.test_case "no limit" `Quick no_limit;
    Alcotest.test_case "silence" `Quick silence;
    Alcotest.test_case "a request that nobody takes" `Quick request_is_not_taken;
    Alcotest.test_case "ten mebibytes" `Quick ten_mebibytes;
    Alcotest.test_case "the client ends" `Quick client_ends;
    Alcotest.test_case "the client ends while it sends" `Quick client_ends_while_it_sends;
    Alcotest.test_case "the client ends while it is idle" `Quick client_ends_while_idle;
  ]
