(* Clients that behave badly. *)

module T = Kirin_testing
module C = T.Connection

let origin = "http://localhost"
let request = "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n"
let check_text = Alcotest.(check string)
let has_status n text = String.starts_with ~prefix:(Printf.sprintf "HTTP/1.1 %d " n) text

(* A limit of the server ends up to a fifth of a second late. *)
let check_limit name expected time =
  if time < expected || time > expected +. 0.5 then
    Alcotest.failf "%s: at %.3f s instead of %g s" name time expected

let check_status name n c =
  if not (has_status n (C.received c)) then
    Alcotest.failf "%s: %S instead of %d" name (C.received c) n

let byte_by_byte () =
  T.run @@ fun t ->
  T.serve t origin (fun _ -> Kirin.text "hello");
  let c = C.connect t origin in
  String.iter
    (fun byte ->
      check_text "no answer before the end" "" (C.received c);
      C.send c (String.make 1 byte);
      T.sleep t 0.1)
    request;
  check_status "it was understood" 200 c;
  Alcotest.(check int) "all was read" (String.length request) (C.bytes_read c);
  Alcotest.(check bool) "it is still open" false (C.is_closed c);
  Alcotest.(check (option (float 0.))) "on both sides" None (C.ended_at c)

(* The times are those that the documentation of the limits has. *)
let too_slow () =
  T.run ~now:0. @@ fun t ->
  T.serve t origin (fun _ -> Kirin.text "hello");
  let c = C.connect t origin in
  C.send c "GET / HT";
  check_limit "closed" 12. (C.await_closed c);
  check_status "the head took too long" 408 c;
  match C.writes c, C.ended_at c with
  | [ (said, _) ], Some ended ->
    check_limit "said" 10. said;
    check_limit "ended" 10. ended
  | writes, _ -> Alcotest.failf "%d writes, or no end" (List.length writes)

(* What a handler finds out about a client that leaves. *)
let endless ending _req =
  Kirin.stream (fun send ->
    let notice exn =
      ending := Some exn;
      raise exn
    in
    try
      while true do
        send "0123456789";
        Kirin.Time_compat.sleep 1.
      done
    with exn -> notice exn)

let leaving () =
  T.run @@ fun t ->
  let ending = ref None in
  T.serve t origin (endless ending);
  let ends name fn =
    ending := None;
    let c = C.connect t origin in
    C.send c request;
    T.sleep t 5.5;
    Alcotest.(check bool) (name ^ ": it goes on") true (!ending = None);
    fn c;
    T.sleep t 5.;
    Alcotest.(check bool) (name ^ ": the handler has noticed") true (!ending <> None);
    Alcotest.(check bool) (name ^ ": the connection is closed") true (C.is_closed c)
  in
  ends "it leaves" C.leave;
  ends "it breaks" C.reset

let takes_little () =
  T.run @@ fun t ->
  let sent = ref 0 in
  let page _req =
    Kirin.stream (fun send ->
      for _ = 1 to 5 do
        send (String.make 1000 'x');
        incr sent
      done)
  in
  T.serve t origin page;
  let c = C.connect t origin in
  C.take_only c 1500;
  C.send c request;
  T.sleep t 10.;
  Alcotest.(check int) "no more than that" 1500 (String.length (C.received c));
  Alcotest.(check int) "so the page has to wait" 1 !sent;
  C.take_only c 0;
  T.sleep t 10.;
  Alcotest.(check int) "nothing" 1500 (String.length (C.received c));
  C.take_only c max_int;
  T.sleep t 0.;
  Alcotest.(check int) "the rest" 5 !sent

let writes () =
  T.run ~now:100. @@ fun t ->
  T.serve t origin (fun _ ->
    Kirin.Response.stream ~length:2 (fun send ->
      send "a";
      Kirin.Time_compat.sleep 2.5;
      send "b"));
  let c = C.connect t origin in
  C.send c request;
  T.sleep t 10.;
  let writes = C.writes c in
  check_text "together they are what was received" (C.received c)
    (String.concat "" (List.map snd writes));
  match writes with
  | [ (first, head_and_a); (second, b) ] ->
    Alcotest.(check (float 0.01)) "the first one at once" 100. first;
    check_status "with the head" 200 c;
    Alcotest.(check bool) "and what there is" true (String.ends_with ~suffix:"a" head_and_a);
    Alcotest.(check (pair (float 0.01) string)) "and later" (102.5, "b") (second, b)
  | _ -> Alcotest.failf "%d writes" (List.length writes)

(* A protocol of its own, without a server. *)
let pair () =
  T.run @@ fun t ->
  let c, flow = C.pair t in
  C.send c "ping";
  let buffer = Cstruct.create 10 in
  let n = Eio.Flow.single_read flow buffer in
  check_text "one way" "ping" (Cstruct.to_string buffer ~len:n);
  Eio.Flow.copy_string "pong" flow;
  check_text "and the other" "pong" (C.received c);
  C.send c "first";
  C.send c "second";
  let n = Eio.Flow.single_read flow buffer in
  check_text "what was sent alone comes alone" "first" (Cstruct.to_string buffer ~len:n);
  Eio.Flow.shutdown flow `Receive;
  (match Eio.Flow.single_read flow buffer with
   | n -> Alcotest.failf "%d bytes for somebody who wants no more" n
   | exception End_of_file -> ());
  Eio.Resource.close flow;
  Alcotest.(check bool) "closed" true (C.is_closed c);
  Alcotest.(check (option (float 0.))) "without a word before" None (C.ended_at c)

(* A client of another library, on the flow. *)
let flow () =
  T.run @@ fun t ->
  T.serve t origin (fun _ -> Kirin.text "hello");
  let c = C.connect t origin in
  let flow = C.flow c in
  let reader = Eio.Buf_read.of_flow flow ~max_size:1000 in
  let answer () =
    let status = Eio.Buf_read.line reader in
    while Eio.Buf_read.line reader <> "" do
      ()
    done;
    status, Eio.Buf_read.take 5 reader
  in
  C.take_only c 200;
  let expected = "HTTP/1.1 200 OK", "hello" in
  for _ = 1 to 5 do
    Eio.Flow.copy_string request flow;
    Alcotest.(check (pair string string)) "what was read makes room" expected (answer ())
  done;
  Alcotest.(check int) "the requests" (5 * String.length request) (C.bytes_read c);
  Alcotest.(check bool) "and the responses" true (String.length (C.received c) > 500);
  Eio.Flow.copy_string request flow;
  T.sleep t 0.;
  C.take_only c max_int;
  Alcotest.(check (pair string string)) "what has waited" expected (answer ());
  Eio.Flow.copy_string request flow;
  Alcotest.(check (pair string string)) "without an end of the room" expected (answer ());
  Eio.Resource.close flow;
  T.sleep t 0.;
  Alcotest.(check bool) "it has left" true (C.is_closed c)

let too_late () =
  T.run @@ fun t ->
  let read flow =
    let buffer = Cstruct.create 100 in
    Cstruct.to_string buffer ~len:(Eio.Flow.single_read flow buffer)
  in
  let c, flow = C.pair t in
  C.send c "in time";
  C.leave c;
  (match C.send c "too late" with
   | () -> Alcotest.fail "it has left"
   | exception Failure _ -> ());
  check_text "what came before" "in time" (read flow);
  Eio.Flow.copy_string "answer" flow;
  check_text "it still listens" "answer" (C.received c);
  (match read flow with
   | text -> Alcotest.failf "%S behind the end" text
   | exception End_of_file -> ());
  let c, flow = C.pair t in
  C.reset c;
  C.send c "lost";
  (match read flow with
   | text -> Alcotest.failf "%S from a broken connection" text
   | exception Eio.Io (Eio.Net.E (Connection_reset _), _) -> ());
  let c, flow = C.pair t in
  Eio.Resource.close flow;
  C.send c "lost";
  Alcotest.(check int) "nobody reads it" 0 (C.bytes_read c);
  let c, flow = C.pair t in
  C.send c "the rest";
  Eio.Resource.close (C.flow c);
  check_text "of a client that has closed its socket" "the rest" (read flow);
  match Eio.Flow.copy_string "answer" flow with
  | () -> Alcotest.fail "nobody listens any more"
  | exception Eio.Io (Eio.Net.E (Connection_reset _), _) -> ()

(* As with a socket: what is cancelled at once has not begun, and what was woken up is
   done although nobody wants it any more. *)
let its_turn () =
  T.run @@ fun t ->
  let c, flow = C.pair t in
  let at_once fn = Eio.Fiber.first (fun () -> ignore (fn ()); "done") (fun () -> "cancelled") in
  let buffer = Cstruct.create 10 in
  C.send c "ping";
  check_text "a read" "cancelled" (at_once (fun () -> Eio.Flow.single_read flow buffer));
  Alcotest.(check int) "nothing was read" 0 (C.bytes_read c);
  check_text "a write" "cancelled" (at_once (fun () -> Eio.Flow.copy_string "pong" flow));
  check_text "nothing was written" "" (C.received c);
  let read () = Cstruct.to_string buffer ~len:(Eio.Flow.single_read flow buffer) in
  check_text "the next read" "ping" (read ());
  let seen = ref "nothing" in
  let in_the_same_moment fn event =
    Eio.Fiber.first
      (fun () -> seen := (try fn () with Eio.Io (Eio.Net.E (Connection_reset _), _) -> "broken"))
      (fun () ->
        T.sleep t 1.;
        event ())
  in
  in_the_same_moment read (fun () -> C.send c "late");
  check_text "a read that has waited" "late" !seen;
  C.take_only c 0;
  in_the_same_moment
    (fun () -> Eio.Flow.copy_string "pong" flow; "written")
    (fun () -> C.reset c);
  check_text "a write that has waited" "broken" !seen

(* A program that closes a connection to end a read of its own waits for ever, and so does
   the other side. *)
let closed_while_it_reads () =
  T.run @@ fun t ->
  let c, flow = C.pair t in
  let read () = Eio.Flow.single_read flow (Cstruct.create 10) in
  let ending =
    Eio.Fiber.first
      (fun () ->
        match read () with
        | _ | (exception (End_of_file | Eio.Io _)) -> "the read has ended")
      (fun () ->
        T.sleep t 1.;
        Eio.Resource.close flow;
        T.sleep t 60.;
        Alcotest.(check bool) "nobody notices" false (C.is_closed c);
        "it still waits")
  in
  check_text "closed meanwhile" "it still waits" ending;
  Alcotest.(check bool) "closed when the read is over" true (C.is_closed c);
  match read () with
  | n -> Alcotest.failf "%d bytes from a connection that is closed" n
  | exception Invalid_argument _ -> ()

let nobody () =
  T.run @@ fun t ->
  match C.connect t origin with
  | _ -> Alcotest.fail "nobody is there"
  | exception Failure _ -> ()

let tests =
  [
    "byte by byte", `Quick, byte_by_byte;
    "too slow", `Quick, too_slow;
    "clients that leave", `Quick, leaving;
    "one that takes little", `Quick, takes_little;
    "writes", `Quick, writes;
    "without a server", `Quick, pair;
    "a flow", `Quick, flow;
    "too late", `Quick, too_late;
    "its turn", `Quick, its_turn;
    "closed while it reads", `Quick, closed_while_it_reads;
    "nobody is there", `Quick, nobody;
  ]
