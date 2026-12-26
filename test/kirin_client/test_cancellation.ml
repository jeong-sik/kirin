(* A request that nobody wants any more. *)

open Scripted_server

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
        (fun () -> ignore (Client.get client url); false)
        (fun () -> server.sleep after; true)
    in
    settle ();
    Alcotest.(check bool) name (after < 5.) cancelled;
    if cancelled then check_int (name ^ ": nothing is left open") 0 (count_open server);
    let before = count server in
    check_hello (name ^ ": the next request") (Client.get client url);
    check_int (name ^ ": on its own connection") (if cancelled then before + 1 else before) (count server)
  done

(* The connection breaks in the same moment. *)
let cancelled_while_sending () =
  run ~client_end:breaking (fun c -> take_only c 1000) @@ fun client server ->
  let body = { Client.content_type = "a/b"; bytes = String.make 100_000 'x' } in
  let cancelled =
    Eio.Fiber.first
      (fun () -> ignore (Client.post client url ~body); false)
      (fun () -> server.sleep 1.; true)
  in
  Alcotest.(check bool) "it is cancelled" true cancelled;
  settle ();
  check_int "nothing is left open" 0 (count_open server)

(* The connection is there in the very moment in which nobody wants it any more. The
   cancellation comes a turn later each time. When the response was complete already, the
   connection may stay, but for the next request: that one opens another connection only if
   none was left. *)
let cancelled_when_it_is_there () =
  let left_after turns =
    let there, set_there = Eio.Promise.create () in
    run ~reach:(fun _ _ -> Eio.Promise.await there) (always hello) @@ fun client server ->
    Eio.Fiber.first
      (fun () -> ignore (Client.get client url))
      (fun () ->
        settle ();
        Eio.Promise.resolve set_there ();
        wait_turns turns);
    settle ();
    let name = Printf.sprintf "%d turns later" turns in
    let left = count_open server and before = count server in
    check_hello (name ^ ": the next request") (Client.get client url);
    check_int (name ^ ": connections") (before + 1 - left) (count server);
    left
  in
  Alcotest.(check (list int)) "none is left, or one" [ 0; 1 ] (after_any_turns left_after)

(* It may begin with something that cannot be taken back, such as emptying a file. *)
let the_function_after_a_cancellation () =
  let when_it_runs turns =
    let seen = ref "never" in
    let there, set_there = Eio.Promise.create () in
    let script =
      serve (fun c _ ->
        Eio.Promise.await there;
        send c hello)
    in
    run script @@ fun client _ ->
    let fn _ = seen := if Eio.Fiber.is_cancelled () then "after it" else "before it" in
    Eio.Fiber.first
      (fun () -> ignore (Client.with_response client `GET url fn))
      (fun () ->
        settle ();
        Eio.Promise.resolve set_there ();
        wait_turns turns);
    !seen
  in
  Alcotest.(check (list string)) "it runs before the cancellation, or never"
    [ "before it"; "never" ]
    (after_any_turns when_it_runs)

let tests =
  [
    Alcotest.test_case "at any time" `Quick cancelled_at_any_time;
    Alcotest.test_case "while it sends" `Quick cancelled_while_sending;
    Alcotest.test_case "when the connection is there" `Quick cancelled_when_it_is_there;
    Alcotest.test_case "the function after that" `Quick the_function_after_a_cancellation;
  ]
