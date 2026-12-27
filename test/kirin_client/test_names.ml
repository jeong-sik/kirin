(* How the client asks for the addresses of names. *)

open Scripted_server

let a_second (t : t) _ = t.sleep 1.
let check_lookups name expected (server : t) =
  Alcotest.(check (list string)) name expected server.lookups

(* Another port, so no connection of before can be used. *)
let get client port = Client.get client (Printf.sprintf "http://server.test:%d/" port)

(* Somebody who does not wait longer than [seconds]. *)
let leaves_after (server : t) seconds ask =
  Eio.Fiber.first (fun () -> ignore (ask ())) (fun () -> server.sleep seconds)

let one_for_all () =
  run ~look_up:a_second (always hello) @@ fun client server ->
  Eio.Fiber.List.iter
    (fun port -> check_hello (string_of_int port) (get client port))
    [ 81; 82; 83 ];
  check_seconds "all at the same time" 1. (server.now ());
  check_lookups "one look-up" [ "server.test" ] server;
  check_hello "somebody later" (get client 84);
  check_lookups "asks again" [ "server.test"; "server.test" ] server

let those_who_leave () =
  run ~look_up:a_second (always hello) @@ fun client server ->
  Eio.Fiber.both
    (fun () -> leaves_after server 0.5 (fun () -> get client 81))
    (fun () -> check_hello "the one who stays" (get client 82));
  check_seconds "in time" 1. (server.now ());
  check_int "one look-up" 1 (List.length server.lookups);
  (* Nothing can stop a thread of the operating system. So who comes next waits for it. *)
  leaves_after server 0.5 (fun () -> get client 83);
  check_hello "somebody after the only one" (get client 84);
  check_seconds "without another look-up" 2. (server.now ());
  check_int "two look-ups" 2 (List.length server.lookups)

let an_exception () =
  let works = ref false in
  let look_up (t : t) _ = t.sleep 1.; if not !works then raise Exit in
  run ~look_up (always hello) @@ fun client server ->
  let get port = match get client port with exception Exit -> "it raises" | _ -> "it returns" in
  Alcotest.(check (list string)) "all see it" [ "it raises"; "it raises" ]
    (Eio.Fiber.List.map get [ 81; 82 ]);
  check_int "one look-up" 1 (List.length server.lookups);
  works := true;
  Alcotest.(check string) "the next one" "it returns" (get 83)

(* As a function of the program raises when it waits for a fiber of its own that somebody has
   cancelled. That is no reason for the client to end. *)
let cancelled_elsewhere () =
  let works = ref false in
  let fails _ _ = if not !works then raise (Eio.Cancel.Cancelled Exit) in
  let check_goes_on client =
    works := true;
    check_hello "the client goes on" (get client 82);
    works := false
  in
  run ~look_up:fails (always hello) (fun client _ ->
    (match get client 81 with
     | exception Eio.Cancel.Cancelled Exit -> ()
     | Ok _ | Error _ -> Alcotest.fail "the exception of the look-up is lost");
    check_goes_on client);
  run ~reach:fails (always hello) (fun client _ ->
    (match get client 81 with
     | Error { reason = Cannot_connect (Eio.Cancel.Cancelled Exit); sent = false } -> ()
     | Error error -> Alcotest.fail (Client.Error.to_string error)
     | Ok _ -> Alcotest.fail "a response without a connection");
    check_goes_on client)

(* {1 The line} *)

let most_at_once = 64

(* [fn] runs while [most_at_once] other names keep the operating system busy for [seconds]. *)
let while_others_ask ~seconds fn =
  let names = List.init most_at_once (Printf.sprintf "host%d.test") in
  let look_up (t : t) name = if List.mem name names then t.sleep seconds in
  run ~look_up (always hello) @@ fun client server ->
  let ask name = ignore (Client.get client ("http://" ^ name ^ "/")) in
  Eio.Fiber.both
    (fun () -> Eio.Fiber.List.iter ask names)
    (fun () ->
      server.sleep 1.;
      check_int "all of them are looked up" most_at_once (List.length server.lookups);
      fn client server);
  server

let times_looked_up name (server : t) =
  List.length (List.filter (String.equal name) server.lookups)

let the_next_one_waits () =
  let server =
    while_others_ask ~seconds:5. @@ fun _ server ->
    Eio.Switch.run @@ fun sw ->
    let another = server.new_client ~sw in
    leaves_after server 1. (fun () -> get another 81);
    (* The place in the line is still there. *)
    Eio.Fiber.List.iter
      (fun port -> check_hello (string_of_int port) (get another port))
      [ 82; 83 ];
    check_seconds "when a place is free" 5. (server.now ())
  in
  check_int "one look-up for all of them" 1 (times_looked_up "server.test" server)

let nobody_waits_any_more () =
  let server =
    while_others_ask ~seconds:15. @@ fun client server ->
    check_outcome "no longer than the limits say" (failed ~sent:false (Timed_out Connect))
      (get client 81);
    check_limit "from its beginning" 11. (server.now ());
    server.sleep 10.;
    check_int "no look-up for nobody" 0 (times_looked_up "server.test" server);
    check_hello "somebody else" (get client 82)
  in
  check_int "gets one" 1 (times_looked_up "server.test" server)

(* Its places are free again, those of the running ones and those in the line. *)
let the_client_ends () =
  for _ = 1 to 2 do
    let names = List.init (2 * most_at_once) (Printf.sprintf "host%d.test") in
    run ~look_up:(fun t name -> if List.mem name names then t.sleep 1000.) (always hello)
    @@ fun client server ->
    let ask client name = Client.get client ("http://" ^ name ^ "/") in
    check_outcome "the requests" (failed ~sent:false Client_closed)
      (when_the_client_ends server ~after:1. (fun another ->
         Eio.Fiber.List.map (ask another) names |> List.hd));
    check_hello "another client" (get client 81);
    check_seconds "at once" 1. (server.now ())
  done

let tests =
  [
    Alcotest.test_case "one look-up for all" `Quick one_for_all;
    Alcotest.test_case "those who leave" `Quick those_who_leave;
    Alcotest.test_case "an exception" `Quick an_exception;
    Alcotest.test_case "cancelled elsewhere" `Quick cancelled_elsewhere;
    Alcotest.test_case "the next one waits in line" `Quick the_next_one_waits;
    Alcotest.test_case "nobody waits any more" `Quick nobody_waits_any_more;
    Alcotest.test_case "the client ends" `Quick the_client_ends;
  ]
