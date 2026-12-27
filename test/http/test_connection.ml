module C = Test_client
module T = Test_responses
module Application = Kirin_http.Application
module Connection = Kirin_http.Connection
module Body = Kirin_http.Body
module Limits = Kirin_http.Limits
module Target = Kirin_http.Target
module Output = Kirin_http.Output

(* Whatever a limit is, it ends up to a tick later. *)
let latest = 1.

let check_time name expected at =
  if at < expected || at > expected +. latest then
    Alcotest.failf "%s: at %gs, not at %gs" name at expected

(* Sends [wire] and waits until the server is done with the connection. *)
let exchange ?limits ?on_failure ?(cuts = []) respond wire =
  C.with_client ?limits ?on_failure respond @@ fun c ->
  List.iter (C.send c) (Wire.split cuts wire);
  ignore (C.await_closed c : float);
  c

let answers ?meths c =
  List.map (fun r -> (r.T.status, T.body r)) (T.responses ?meths (C.received c))

let check_answers ?meths name expected c =
  Alcotest.(check (list (pair int string))) name expected (answers ?meths c)

let check_reports name ?(failures = []) ?(troubles = []) (c : C.t) =
  Alcotest.(check (list string)) (name ^ ": failures") failures (List.rev c.failures);
  Alcotest.(check (list string)) (name ^ ": troubles") troubles (List.rev c.troubles)

let check_endings name expected c =
  Alcotest.(check (list string)) (name ^ ": how it ended") expected (C.endings c)

let first c = List.hd (T.responses (C.received c))
let ok ~sleep:_ _ = C.text "ok"

(* The bytes that each request has cost, as the server counts them. *)
let sent (c : C.t) = List.rev_map (fun (_, f) -> f.Application.sent) c.finished
let seconds (c : C.t) = List.rev_map (fun (_, f) -> f.Application.seconds) c.finished

let chunked chunks =
  String.concat ""
    (List.map (fun s -> Printf.sprintf "%x\r\n%s\r\n" (String.length s) s) chunks)
  ^ "0\r\n\r\n"

let transfer_chunked = ("Transfer-Encoding", "chunked")

(* -- requests and responses ------------------------------------------- *)

let every_byte () =
  let respond ~sleep:_ _ = C.text ~headers:[ ("X-A", "b") ] "hello" in
  let c = exchange respond (C.request ~headers:C.close "/") in
  Alcotest.(check string) "the response"
    "HTTP/1.1 200 OK\r\nX-A: b\r\ncontent-length: 5\r\nconnection: close\r\n\
     date: Thu, 01 Jan 1970 00:00:00 GMT\r\n\r\nhello"
    (C.received c);
  Alcotest.(check int) "in one write" 1 (List.length (C.writes c));
  check_reports "a success" c

let status_lines () =
  let check status expected =
    let c = exchange (fun ~sleep:_ _ -> C.text ~status "") (C.request ~headers:C.close "/") in
    let first_line = List.hd (String.split_on_char '\r' (C.received c)) in
    Alcotest.(check string) expected expected first_line
  in
  check `OK "HTTP/1.1 200 OK";
  check `Unprocessable_entity "HTTP/1.1 422 Unprocessable Content";
  (* The space stays when there are no words (RFC 9112, 4). *)
  check (`Code 599) "HTTP/1.1 599 "

let one_after_another () =
  let respond ~sleep:_ (r : Application.request) =
    C.text (r.target.path ^ " " ^ Body.to_string r.body)
  in
  let wire =
    C.request "/a" ^ C.request ~meth:"POST" ~body:"hello" "/b"
    ^ C.request ~meth:"POST" ~headers:[ transfer_chunked ] "/c"
    ^ chunked [ "wo"; "rld" ]
    ^ C.request ~headers:C.close "/d"
  in
  for cut = 0 to String.length wire - 1 do
    check_answers (Printf.sprintf "cut at %d" cut)
      [ (200, "/a "); (200, "/b hello"); (200, "/c world"); (200, "/d ") ]
      (exchange ~cuts:[ cut ] respond wire)
  done

let whether_it_goes_on () =
  let check name ?version ?headers ?(answer = []) ~goes_on connection =
    let respond ~sleep:_ _ = C.text ~headers:answer "ok" in
    let c = exchange respond (C.request ?version ?headers "/" ^ C.request ~headers:C.close "/") in
    Alcotest.(check int) name (if goes_on then 2 else 1) (List.length (answers c));
    Alcotest.(check (option string)) (name ^ ": the header") connection
      (T.header "connection" (first c))
  in
  let keep_alive = [ ("Connection", "Keep-Alive") ] in
  check "HTTP/1.1" ~goes_on:true None;
  check "HTTP/1.1, the client closes" ~headers:[ ("Connection", "Close") ] ~goes_on:false
    (Some "close");
  check "HTTP/1.0" ~version:"1.0" ~goes_on:false (Some "close");
  check "HTTP/1.0 keep-alive" ~version:"1.0" ~headers:keep_alive ~goes_on:true (Some "keep-alive");
  check "the handler closes" ~answer:C.close ~goes_on:false (Some "close");
  check "the handler has another option" ~answer:[ ("Connection", "Upgrade, Keep-Alive") ]
    ~goes_on:true (Some "upgrade")

let send_all chunks send = List.iter send chunks

let framing () =
  let check name ?(meth = "GET") ?(version = "1.1") response ~framing ?(goes_on = true) body =
    let respond ~sleep:_ (r : Application.request) =
      if r.target.path = "/next" then C.text "next" else response
    in
    let headers = if version = "1.0" then [ ("Connection", "keep-alive") ] else [] in
    let c =
      exchange respond (C.request ~meth ~version ~headers "/" ^ C.request ~headers:C.close "/next")
    in
    let got = T.responses ~meths:[ meth ] (C.received c) in
    let kind =
      match (List.hd got).T.body with
      | No_body -> "none"
      | Sized _ -> "sized"
      | Chunked _ -> "chunked"
      | Until_close _ -> "until close"
    in
    Alcotest.(check string) (name ^ ": framing") framing kind;
    Alcotest.(check (list string)) (name ^ ": bodies")
      (if goes_on then [ body; "next" ] else [ body ])
      (List.map T.body got);
    Alcotest.(check bool) (name ^ ": reset") false c.was_reset
  in
  let chunks = [ "one,"; ""; "two" ] in
  let stale = [ ("Content-Length", "99"); ("transfer-encoding", "gzip") ] in
  check "text" (C.text "abc") ~framing:"sized" "abc";
  check "a stale length" (C.text ~headers:stale "abc") ~framing:"sized" "abc";
  check "no text" (C.text "") ~framing:"sized" "";
  check "chunks" (C.stream (send_all chunks)) ~framing:"chunked" "one,two";
  check "no chunks" (C.stream ignore) ~framing:"chunked" "";
  check "a known length" (C.stream ~length:7 (send_all chunks)) ~framing:"sized" "one,two";
  check "a known length of zero" (C.stream ~length:0 ignore) ~framing:"sized" "";
  check "HTTP/1.0" ~version:"1.0" (C.stream (send_all chunks)) ~framing:"until close"
    ~goes_on:false "one,two";
  check "HTTP/1.0 and a known length" ~version:"1.0" (C.stream ~length:7 (send_all chunks))
    ~framing:"sized" "one,two";
  let not_called _ = failwith "the writer must not run" in
  check "HEAD" ~meth:"HEAD" (C.stream not_called) ~framing:"none" "";
  check "204" { (C.stream not_called) with status = `No_content } ~framing:"none" "";
  check "304" { (C.text "abc") with status = `Not_modified } ~framing:"none" ""

let length_of_head_responses () =
  let check name response expected =
    let c =
      exchange (fun ~sleep:_ _ -> response) (C.request ~meth:"HEAD" ~headers:C.close "/")
    in
    match T.responses ~meths:[ "HEAD" ] (C.received c) with
    | [ r ] -> Alcotest.(check (option string)) name expected (T.header "content-length" r)
    | rs -> Alcotest.failf "%s: %d responses" name (List.length rs)
  in
  check "of the text" (C.text "abc") (Some "3");
  check "of the stream" (C.stream ~length:7 ignore) (Some "7");
  check "unknown" (C.stream ignore) None;
  check "only the handler knows" (C.text ~headers:[ ("Content-Length", "12") ] "") (Some "12");
  check "nonsense" (C.text ~headers:[ ("Content-Length", "-1") ] "") None;
  check "204" (C.text ~status:`No_content "abc") None;
  check "304" (C.text ~status:`Not_modified "abc") None

let the_date () =
  let respond ~sleep _ =
    sleep 5.;
    C.text ~headers:[ ("Date", "Sun, 06 Nov 1994 08:49:37 GMT") ] "ok"
  in
  let check name respond expected =
    let c = exchange respond (C.request ~headers:C.close "/") in
    let dates = List.filter (fun (name, _) -> name = "date") (first c).headers in
    Alcotest.(check (list string)) name [ expected ] (List.map snd dates)
  in
  check "of the response" (fun ~sleep _ -> sleep 5.; C.text "ok") "Thu, 01 Jan 1970 00:00:05 GMT";
  check "the handler's own" respond "Sun, 06 Nov 1994 08:49:37 GMT"

let options_for_the_server () =
  let c = exchange ok (C.request ~meth:"OPTIONS" "*" ^ C.request ~headers:C.close "/") in
  check_answers "it is there" [ (200, ""); (200, "ok") ] c

(* -- request bodies ---------------------------------------------------- *)

let reader body =
  let source = Body.source body in
  fun n ->
    let dst = Cstruct.create n in
    Cstruct.to_string ~len:(Eio.Flow.single_read source dst) dst

let read_some body n = reader body n

let next = C.request ~headers:C.close "/next"

(* Answers [/next] with "next", and any other request with what [fn] makes of
   its body. *)
let with_body fn ~sleep:_ (r : Application.request) =
  if r.target.path = "/next" then C.text "next" else C.text (fn r.body)

let post ?(headers = []) body = C.request ~meth:"POST" ~headers ~body "/"
let announce ?(headers = []) n =
  C.request ~meth:"POST" ~headers:(("Content-Length", string_of_int n) :: headers) "/"

let what_a_handler_leaves () =
  let hows =
    [ ("all", Body.to_string, "hello"); ("nothing", (fun _ -> "-"), "-");
      ("a part", (fun b -> read_some b 2), "he") ]
  in
  let wires =
    [ ("sized", post "hello");
      ("chunked", C.request ~meth:"POST" ~headers:[ transfer_chunked ] "/" ^ chunked [ "hel"; "lo" ]);
      ("on a GET", C.request ~body:"hello" "/") ]
  in
  List.iter
    (fun (how, fn, expected) ->
      List.iter
        (fun (kind, wire) ->
          check_answers (kind ^ ", reading " ^ how) [ (200, expected); (200, "next") ]
            (exchange (with_body fn) (wire ^ next)))
        wires)
    hows

let too_much_is_left () =
  let limits = { Limits.default with unread = 10 } in
  let check name ~goes_on wire =
    let c = exchange ~limits (with_body (fun _ -> "ok")) (wire ^ next) in
    check_answers name (if goes_on then [ (200, "ok"); (200, "next") ] else [ (200, "ok") ]) c;
    Alcotest.(check (option string)) (name ^ ": the header")
      (if goes_on then None else Some "close")
      (T.header "connection" (first c));
    Alcotest.(check bool) (name ^ ": the server ends its side first") (not goes_on)
      (Option.is_some (C.ended_at c))
  in
  let chunked_post n =
    C.request ~meth:"POST" ~headers:[ transfer_chunked ] "/" ^ chunked [ String.make n 'x' ]
  in
  check "sized, short" ~goes_on:true (post (String.make 10 'x'));
  check "sized, long" ~goes_on:false (post (String.make 11 'x'));
  check "chunked, short" ~goes_on:true (chunked_post 10);
  check "chunked, long" ~goes_on:false (chunked_post 11)

(* A client that does not send what it announced must not hold up the
   response for long. *)
let the_rest_never_comes () =
  C.with_client (with_body (fun _ -> "ok")) @@ fun c ->
  C.send c (announce 5 ^ "he");
  let closed = C.await_closed c in
  check_answers "the response" [ (200, "ok") ] c;
  check_time "the response" Limits.default.close (C.last_write c);
  check_time "the end" (2. *. Limits.default.close) closed

(* A streamed response may still read the request. *)
let echo ~sleep:_ (r : Application.request) =
  C.stream (fun send ->
    let source = Body.source r.body in
    let buffer = Cstruct.create 3 in
    let rec go () =
      match Eio.Flow.single_read source buffer with
      | n -> send (Cstruct.to_string ~len:n buffer); go ()
      | exception End_of_file -> ()
    in
    go ())

let echoed () =
  let c = exchange echo (post "hello world" ^ C.request ~meth:"POST" ~headers:C.close ~body:"x" "/") in
  check_answers "both ways at once" [ (200, "hello world"); (200, "x") ] c;
  let nothing ~sleep:_ _ = C.stream (fun send -> send "ok") in
  check_answers "a stream that reads nothing" [ (200, "ok"); (200, "ok") ]
    (exchange nothing (post "hello" ^ C.request ~headers:C.close "/"))

let expect = [ ("Expect", "100-continue") ]
let go_ahead = "HTTP/1.1 100 Continue\r\n\r\n"

(* The client waits for the go-ahead, and does not take it. *)
let the_go_ahead_is_lost () =
  (* The time of the handler goes on meanwhile, so this has to be shorter. *)
  let limits = { Limits.default with write = 5. } in
  C.with_client ~limits (with_body Body.to_string) @@ fun c ->
  C.take_only c 0;
  C.send c (announce ~headers:expect 5);
  check_time "the server does not wait for the body too" limits.write (C.await_closed c);
  Alcotest.(check (list string)) "the handler did nothing wrong"
    [ "the connection ended inside the body" ] c.failures

let the_go_ahead () =
  C.with_client (with_body Body.to_string) (fun c ->
    C.send c (announce ~headers:expect 5);
    c.sleep 1.;
    Alcotest.(check string) "asked for the body" go_ahead (C.received c);
    C.send c "he";
    c.sleep 1.;
    C.send c ("llo" ^ next);
    ignore (C.await_closed c);
    check_answers "once" [ (100, ""); (200, "hello"); (200, "next") ] c);
  check_answers "not when the body is there" [ (200, "hello"); (200, "next") ]
    (exchange (with_body Body.to_string) (announce ~headers:expect 5 ^ "hello" ^ next));
  let c = exchange (with_body (fun _ -> "no")) (announce ~headers:expect 5) in
  check_answers "not when nobody reads" [ (200, "no") ] c;
  Alcotest.(check (option string)) "nobody knows what comes next" (Some "close")
    (T.header "connection" (first c));
  let late ~sleep:_ (r : Application.request) =
    C.stream (fun send -> send "a"; send (Body.to_string r.body))
  in
  C.with_client late (fun c ->
    C.send c (announce ~headers:(expect @ C.close) 5);
    c.sleep 1.;
    C.send c "hello";
    ignore (C.await_closed c);
    check_answers "not inside a response" [ (200, "ahello") ] c)

(* What is known about a request does not stay for the one after it. *)
let the_second_request () =
  let respond ~sleep:_ (r : Application.request) =
    match r.target.path with
    | "/first" -> C.text "first"
    | "/fails" -> C.stream (fun _ -> failwith "before it has sent anything")
    | _ -> C.text (Body.to_string r.body)
  in
  C.with_client respond (fun c ->
    C.send c (C.request "/first");
    c.sleep 1.;
    C.send c (announce ~headers:(expect @ C.close) 5);
    c.sleep 1.;
    C.send c "hello";
    ignore (C.await_closed c);
    check_answers "it gets its go-ahead" [ (200, "first"); (100, ""); (200, "hello") ] c);
  let c = exchange respond (C.request "/first" ^ C.request ~headers:C.close "/fails") in
  Alcotest.(check (list int)) "it gets a response when it fails" [ 200; 500 ]
    (List.map fst (answers c))

let bodies_that_fail () =
  let check name ?limits wire expected failure =
    let c = exchange ?limits (with_body Body.to_string) wire in
    Alcotest.(check int) name expected (first c).status;
    Alcotest.(check (option string)) (name ^ ": the header") (Some "close")
      (T.header "connection" (first c));
    check_reports name ~failures:[ failure ] c
  in
  let limits = { Limits.default with body_size = 4 } in
  check "too long" ~limits (post "hello" ^ next) 413 "the body is longer than 4 bytes";
  check "malformed"
    (C.request ~meth:"POST" ~headers:[ transfer_chunked ] "/" ^ "x\r\n" ^ next)
    400 "malformed chunked body";
  check "it stops" (announce 5 ^ "hell") 408 "the client stopped sending the body";
  let c = exchange ~limits echo (post "hello") in
  Alcotest.(check int) "read by the writer of the response" 413 (first c).status;
  C.with_client (with_body Body.to_string) @@ fun c ->
  C.send c (announce 5 ^ "hell");
  C.leave c;
  ignore (C.await_closed c);
  check_reports "it ends" ~failures:[ "the connection ended inside the body" ] c

(* A slow client may take as long as it needs, but not longer than the bytes it
   sends allow. *)
let slow_bodies () =
  let limits = { Limits.default with body = 20.; body_rate = 100; handler = 30. } in
  let upload ~bytes ~every =
    C.with_client ~limits (with_body (fun b -> string_of_int (String.length (Body.to_string b))))
    @@ fun c ->
    C.send c (announce ~headers:C.close 10_000);
    Eio.Fiber.first
      (fun () -> ignore (C.await_closed c))
      (fun () ->
        for _ = 1 to 10_000 / bytes do
          c.sleep every;
          C.send c (String.make bytes 'x')
        done;
        ignore (C.await_closed c));
    c
  in
  (* 100 seconds in all, more than the handler has: its time stands still. *)
  check_answers "fast enough" [ (200, "10000") ] (upload ~bytes:200 ~every:2.);
  let c = upload ~bytes:50 ~every:1. in
  Alcotest.(check int) "too slow" 408 (first c).status;
  (* After 39 seconds 1950 bytes have come, which allow 20 + 19.5 seconds. The
     next ones are half a second late. *)
  check_time "too slow" 39.5 (C.last_write c)

(* What a handler does between two reads is not the client's fault. *)
let slow_reader () =
  let limits = { Limits.default with body = 5.; handler = infinity } in
  let respond ~sleep (r : Application.request) =
    let read = reader r.body in
    let first = read 2 in
    sleep 20.;
    C.text (first ^ read 3)
  in
  C.with_client ~limits respond @@ fun c ->
  C.send c (announce ~headers:C.close 5 ^ "he");
  c.sleep 23.;
  C.send c "llo";
  ignore (C.await_closed c);
  check_answers "three seconds were waited for" [ (200, "hello") ] c

(* -- time limits -------------------------------------------------------- *)

let idle () =
  C.with_client ok (fun c ->
    check_time "without a request" Limits.default.idle (C.await_closed c);
    Alcotest.(check string) "silently" "" (C.received c);
    check_reports "idle" c);
  C.with_client ok (fun c ->
    c.sleep 50.;
    C.send c (C.request "/");
    check_time "after a request" (50. +. Limits.default.idle) (C.await_closed c);
    check_answers "one response" [ (200, "ok") ] c;
    check_reports "idle after a request" c)

let slow_head () =
  C.with_client ok @@ fun c ->
  Eio.Fiber.first
    (fun () -> ignore (C.await_closed c))
    (fun () -> while true do C.send c "G"; c.sleep 3. done);
  Alcotest.(check int) "408" 408 (first c).status;
  check_time "408" Limits.default.head (C.last_write c);
  check_reports "slow" ~failures:[ "the head of the request did not arrive in time" ] c

let slow_handlers () =
  let check name ?set ~takes expected at =
    let respond ~sleep (r : Application.request) =
      Option.iter r.time.set set;
      sleep takes;
      C.text "ok"
    in
    let c = exchange respond (C.request "/" ^ C.request ~headers:C.close "/") in
    Alcotest.(check (list int)) name [ expected; expected ] (List.map fst (answers c));
    check_time name at (C.first_write c)
  in
  check "in time" ~takes:29. 200 29.;
  check "too slow" ~takes:40. 504 30.;
  check "a longer limit" ~set:100. ~takes:90. 200 90.;
  check "a shorter limit" ~set:5. ~takes:20. 504 5.;
  check "no limit" ~set:infinity ~takes:1000. 200 1000.

(* A router gives a handler the time that is left, and answers for one that does
   not get through. The middlewares around it still have time for that. *)
let time_for_a_part () =
  let check name ?set ?(beside = 0.) ~takes expected at =
    let respond ~sleep (r : Application.request) =
      sleep 10.;
      let part (time : Application.time) = Option.iter time.set set; sleep takes; C.text "ok" in
      let another_part () = r.time.inside (fun _ -> sleep beside) in
      let response =
        match Eio.Fiber.pair another_part (fun () -> r.time.inside part) with
        | Ok (), Ok response -> response
        | Error `Timeout, Ok _ -> C.text "the other part was too slow"
        | _, Error `Timeout -> C.text ~status:`Gateway_timeout "from the router"
      in
      sleep 15.;
      response
    in
    let c = exchange respond (C.request ~headers:C.close "/") in
    check_answers name [ expected ] c;
    check_reports name c;
    check_time name at (C.last_write c)
  in
  check "in time" ~takes:19. (200, "ok") 44.;
  check "too slow" ~takes:100. (504, "from the router") 45.;
  check "a longer limit" ~set:100. ~takes:90. (200, "ok") 115.;
  check "too slow, next to one that is not" ~beside:5. ~takes:100. (504, "from the router") 45.

(* Until the writer of a stream has sent something, its client can get another response. So what
   it does before that can have the time that the handler has left. *)
let time_for_a_writer () =
  let check name ?set ?(later = 0.) ~handler steps expected at =
    let respond ~sleep (r : Application.request) =
      Option.iter r.time.set set;
      sleep handler;
      let step seconds =
        match r.time.inside (fun _ -> sleep seconds) with
        | Ok () -> ()
        | Error `Timeout -> raise Application.Too_slow
      in
      C.stream (fun send ->
        List.iter step steps;
        send "a";
        step later;
        send "b")
    in
    let c = exchange respond (C.request "/" ^ C.request ~headers:C.close "/") in
    check_answers name [ expected; expected ] c;
    check_time name at (C.first_write c)
  in
  let too_slow = 504, "the handler took too long" in
  check "in time" ~handler:10. [ 5.; 5. ] (200, "ab") 20.;
  check "too slow" ~handler:10. [ 100. ] too_slow 30.;
  check "two steps have no more time than one" ~handler:10. [ 15.; 15. ] too_slow 30.;
  check "a longer limit" ~set:100. ~handler:10. [ 80. ] (200, "ab") 90.;
  check "no limit after the first bytes" ~later:100. ~handler:10. [ 5. ] (200, "ab") 15.

(* While the client is slow the limit stands still that runs at the moment. *)
let a_slow_body_for_a_part () =
  let check name respond =
    let limits = { Limits.default with body = 20.; handler = 30. } in
    C.with_client ~limits (fun ~sleep r -> sleep 25.; respond ~sleep r) @@ fun c ->
    C.send c (announce ~headers:C.close 5);
    c.sleep 40.;
    C.send c "hello";
    ignore (C.await_closed c);
    check_answers name [ (200, "hello") ] c
  in
  let read (r : Application.request) = C.text (Body.to_string r.body) in
  let in_a_part (r : Application.request) =
    match r.time.inside (fun _ -> read r) with
    | Ok response -> response
    | Error `Timeout -> C.text "too slow"
  in
  check "the part reads it" (fun ~sleep:_ r -> in_a_part r);
  check "it is read after the part" (fun ~sleep:_ r ->
    match r.time.inside ignore with
    | Ok () -> read r
    | Error `Timeout -> C.text "too slow");
  check "one part reads it, and another one has ended" (fun ~sleep r ->
    let another_part () = ignore (r.time.inside (fun _ -> sleep 1.) : (unit, _) result)
    and part () = sleep 0.5; r.time.inside (fun _ -> sleep 1.; read r) in
    snd (Eio.Fiber.pair another_part part) |> Result.value ~default:(C.text "too slow"))

(* The client reads nothing, or stops half way. *)
let stalled_clients () =
  let megabyte = String.make (1024 * 1024) 'x' in
  let check name ~takes response =
    C.with_client (fun ~sleep:_ _ -> response) @@ fun c ->
    C.take_only c takes;
    C.send c (C.request "/");
    check_time name Limits.default.write (C.await_closed c);
    Alcotest.(check int) (name ^ ": what it took") takes (String.length (C.received c));
    check_reports name c;
    check_endings name [ "GET / 200 stalled" ] c;
    Alcotest.(check (list int)) (name ^ ": what is counted") [ takes ] (sent c)
  in
  check "nothing" ~takes:0 (C.text "ok");
  check "a part of a text" ~takes:100_000 (C.text megabyte);
  check "a part of a stream" ~takes:100_000
    (C.stream (fun send -> while true do send megabyte done));
  (* A writer that would rather go on without this client is not asked. *)
  check "a stream that hides the failure" ~takes:0
    (C.stream (fun send -> try send "a" with Output.Failed _ -> ()))

let slow_clients () =
  let megabyte = String.make (1024 * 1024) 'x' in
  C.with_client (fun ~sleep:_ _ -> C.text megabyte) @@ fun c ->
  C.take_only c 0;
  C.send c (C.request ~headers:C.close "/");
  let rec read () =
    if not (C.is_closed c) then begin
      c.sleep 50.;
      C.take_only c Output.slice_size;
      read ()
    end
  in
  read ();
  check_answers "slowly, but all of it" [ (200, megabyte) ] c;
  check_reports "slow" c;
  check_endings "slow" [ "GET / 200 whole" ] c

(* -- failures ------------------------------------------------------------ *)

let secret = "secret"

let failing_handlers () =
  let check name ?(expected = 500) ~failure respond =
    let respond ~sleep (r : Application.request) =
      if r.target.path = "/next" then C.text "next" else respond ~sleep r
    in
    let c = exchange respond (post "hello" ^ next) in
    Alcotest.(check (list int)) (name ^ ", and the connection goes on") [ expected; 200 ]
      (List.map fst (answers c));
    check_reports name ~failures:[ failure ] c
  in
  let failure = Printexc.to_string (Failure secret) in
  check "it raises" ~failure (fun ~sleep:_ _ -> failwith secret);
  check "after a part of the body" ~failure (fun ~sleep:_ r ->
    ignore (read_some r.body 2); failwith secret);
  check "the writer raises first" ~failure (fun ~sleep:_ _ -> C.stream (fun _ -> failwith secret));
  check "a length that is wrong from the start" (fun ~sleep:_ _ -> C.stream ~length:3 ignore)
    ~failure:"the body has 0 bytes but declares a length of 3";
  (* Another part of the program stopped what the handler waits for. This is
     not a cancellation of the handler. *)
  let cancelled = Eio.Cancel.Cancelled (Failure "stopped") in
  check "awaiting work that was stopped" ~failure:(Printexc.to_string cancelled)
    (fun ~sleep:_ _ -> raise cancelled);
  let unsendable name response why =
    check name (fun ~sleep:_ _ -> response) ~failure:("the response cannot be sent: " ^ why)
  in
  unsendable "a header with a line break"
    { (C.text "ok") with headers = Http.Header.of_list [ ("X-A", "b\r\nSet-Cookie: c") ] }
    {|the header "X-A" has a character that no header may have|};
  unsendable "a name with a space"
    { (C.text "ok") with headers = Http.Header.of_list [ ("X A", "b") ] }
    {|the header "X A" has a character that no header may have|};
  unsendable "a status that is not final" (C.text ~status:`Continue "")
    "100 is not the status of a final response";
  unsendable "a status of four digits" (C.text ~status:(`Code 2000) "")
    "2000 is not the status of a final response";
  unsendable "a 101 that leads nowhere" (C.text ~status:`Switching_protocols "")
    "a 101 that says nothing about what follows";
  unsendable "an upgrade that is a 200" { (C.text "") with body = Upgrade ignore }
    "an upgrade with the status 200 instead of 101"

let failing_failures () =
  let check name on_failure why =
    let c =
      exchange ~on_failure (fun ~sleep:_ _ -> failwith secret) (C.request ~headers:C.close "/")
    in
    check_answers name [ (500, "") ] c;
    check_reports name c
      ~failures:[ Printexc.to_string (Failure secret) ]
      ~troubles:[ "no response from on_failure: " ^ why ]
  in
  check "on_failure raises" (fun _ _ -> failwith "again") (Printexc.to_string (Failure "again"));
  check "its response cannot be sent"
    (fun _ _ -> C.text ~headers:[ ("a b", "") ] "x")
    {|the response cannot be sent: the header "a b" has a character that no header may have|};
  check "its writer raises"
    (fun _ _ -> C.stream (fun _ -> failwith "again"))
    (Printexc.to_string (Failure "again"));
  let c = exchange ok "nonsense\r\n\r\n" ~on_failure:(fun _ _ -> failwith "again") in
  check_answers "a malformed request" [ (400, "") ] c

(* The client must be able to tell that something is missing. A body without a
   length and without chunks ends with the connection: there, only a reset
   tells. *)
let check_cut name ?(reset = false) ?trouble ?(ending = "cut") (c : C.t) =
  (match T.parse_responses (C.received c), reset with
   | Error ([], _), false | Ok [ { body = Until_close _; _ } ], true -> ()
   | Error (whole, _), _ -> Alcotest.failf "%s: %d whole responses" name (List.length whole)
   | Ok _, _ -> Alcotest.failf "%s: looks complete" name);
  Alcotest.(check bool) (name ^ ": reset") reset c.was_reset;
  check_reports name ~troubles:(Option.to_list trouble) c;
  check_endings name [ "GET / 200 " ^ ending ] c

let cut_responses () =
  let check name ?(version = "1.1") ?(reset = false) ~cut response =
    exchange (fun ~sleep:_ _ -> response) (C.request ~version "/" ^ C.request "/")
    |> check_cut name ~reset ~trouble:cut
  in
  let raises send = send "partial"; failwith secret in
  let raised = Printexc.to_string (Failure secret) in
  check "chunks" ~cut:raised (C.stream raises);
  check "a known length" ~cut:raised (C.stream ~length:20 raises);
  check "until the end of the connection" ~version:"1.0" ~reset:true ~cut:raised (C.stream raises);
  check "too short" (C.stream ~length:20 (fun send -> send "partial"))
    ~cut:"the body has 7 bytes but declares a length of 20";
  let too_long = "the body has 7 bytes but declares a length of 5" in
  check "too long" ~cut:too_long (C.stream ~length:5 (fun send -> send "ab"; send "cdefg"));
  check "too long, and the writer hides it" ~cut:too_long
    (C.stream ~length:5 (fun send -> send "ab"; try send "cdefg" with _ -> ()));
  (* Another part of the program stopped what the writer waits for. *)
  let cancelled = Eio.Cancel.Cancelled (Failure "stopped") in
  check "awaiting work that was stopped" ~cut:(Printexc.to_string cancelled)
    (C.stream (fun send -> send "partial"; raise cancelled))

(* A send that was cancelled may have left half a chunk. *)
let interrupted_sends () =
  let check name ?(version = "1.1") ?(reset = false) ?length
      ?(trouble = Printexc.to_string (Output.Failed Interrupted)) writer =
    let respond ~sleep _ = C.stream ?length (writer ~sleep) in
    C.with_client respond @@ fun c ->
    C.take_only c 1000;
    C.send c (C.request ~version "/" ^ C.request "/");
    c.sleep 10.;
    C.take_only c max_int;
    ignore (C.await_closed c);
    check_cut name ~reset ~trouble c
  in
  let big = String.make 100_000 'x' in
  let give_up ~sleep send = Eio.Fiber.first (fun () -> send big) (fun () -> sleep 2.) in
  check "the writer returns" (fun ~sleep send -> give_up ~sleep send);
  check "the writer goes on" (fun ~sleep send ->
    give_up ~sleep send;
    try send "more" with Output.Failed _ -> ());
  check "a known length" ~length:100_000 (fun ~sleep send -> give_up ~sleep send);
  check "until the end of the connection" ~version:"1.0" ~reset:true (fun ~sleep send ->
    give_up ~sleep send);
  (* The cause is reported, not that it has cancelled a send. *)
  check "another fiber of the writer raises" ~trouble:(Printexc.to_string (Failure secret))
    (fun ~sleep send ->
      Eio.Fiber.both (fun () -> send big) (fun () -> sleep 2.; failwith secret))

(* The server ends in the middle of a response. *)
let cancelled_servers () =
  let writer ~sleep send = send "partial"; sleep 10.; send "rest" in
  let cut ?(version = "1.1") ?length () =
    let respond ~sleep _ = C.stream ?length (writer ~sleep) in
    C.with_client respond @@ fun c ->
    C.send c (C.request ~version "/");
    c.sleep 5.;
    c.cancel ();
    check_time "it ends at once" 5. (C.await_closed c);
    c
  in
  let ending = "stopped" in
  check_cut "until the end of the connection" ~reset:true ~ending (cut ~version:"1.0" ());
  check_cut "chunks" ~ending (cut ());
  check_cut "a known length" ~ending (cut ~length:11 ());
  C.with_client ok @@ fun c ->
  C.send c (C.request "/");
  c.sleep 5.;
  c.cancel ();
  ignore (C.await_closed c);
  check_answers "a whole response" [ (200, "ok") ] c;
  check_endings "a whole response" [ "GET / 200 whole" ] c;
  Alcotest.(check bool) "stays one" false c.was_reset

(* The response to a malformed request can fail as well. *)
let failing_refusals () =
  let on_failure _ _ = C.stream (fun send -> send "sor"; failwith secret) in
  let c = exchange ~on_failure ok "nonsense\r\n\r\n" in
  check_reports "its writer raises" c
    ~failures:[ "malformed request line" ]
    ~troubles:[ Printexc.to_string (Failure secret) ];
  check_endings "its writer raises" [ "? 200 cut" ] c;
  match T.parse_responses (C.received c) with
  | Error ([], _) -> ()
  | Error (_ :: _, _) | Ok _ -> Alcotest.fail "it looks complete"

(* A client that could still be sending has to get its response first. *)
let how_it_ends () =
  let check name ?version ?headers ?(answer = []) ?(handler = fun _ -> "ok") ~lingers wire =
    let respond ~sleep:_ (r : Application.request) = C.text ~headers:answer (handler r.body) in
    let c = exchange respond (wire ?version ?headers ()) in
    Alcotest.(check (option (float 0.))) (name ^ ": the server ends its side")
      (if lingers then Some 0. else None)
      (C.ended_at c);
    let expected = if lingers then Limits.default.close else 0. in
    Alcotest.(check (float 0.2)) (name ^ ": when") expected (C.await_closed c)
  in
  let get ?version ?headers () = C.request ?version ?headers "/" in
  let post ?version ?headers () = C.request ?version ?headers ~meth:"POST" ~body:"hello" "/" in
  check "the client closes" ~headers:C.close ~lingers:false get;
  check "the client closes, and its body was read" ~headers:C.close ~handler:Body.to_string
    ~lingers:false post;
  check "the client closes, but its body was not read" ~headers:C.close ~lingers:true post;
  check "HTTP/1.0" ~version:"1.0" ~lingers:false get;
  check "the handler closes" ~answer:C.close ~lingers:true get

let short_limits () =
  let limits = { Limits.default with handler = 0.5 } in
  let respond ~sleep _ = sleep 10.; C.text "ok" in
  let c = exchange ~limits respond (C.request ~headers:C.close "/") in
  let at = C.last_write c in
  if at < 0.5 || at > 0.56 then Alcotest.failf "it ended at %gs" at

let malformed_requests () =
  let check wire expected =
    let c = exchange ok (wire ^ C.request "/") in
    Alcotest.(check (list int)) (Printf.sprintf "%S" wire) [ expected ] (List.map fst (answers c));
    Alcotest.(check (option string)) "it closes" (Some "close") (T.header "connection" (first c));
    Alcotest.(check int) "it is reported" 1 (List.length c.failures);
    Alcotest.(check bool) "the client can read the answer" true
      (Option.is_some (C.ended_at c))
  in
  check "GET / HTTP/1.1\nHost: t\n\n" 400;
  check "GET /../a HTTP/1.1\r\nHost: t\r\n\r\n" 400;
  check "GET / HTTP/2.0\r\nHost: t\r\n\r\n" 505;
  check "GET / HTTP/1.1\r\nHost: t\r\nContent-Length: 1\r\nContent-Length: 1\r\n\r\n" 400;
  check "GET / HTTP/1.1\r\nHost: t\r\nTransfer-Encoding: gzip, chunked\r\n\r\n" 501;
  check ("GET / HTTP/1.1\r\nHost: t\r\nA: " ^ String.make 70_000 'a') 431;
  let c = exchange ok "HEAD / HTTP/1.1\r\nHost: t\r\nContent-Length: x\r\n\r\n" in
  Alcotest.(check (list int)) "no body for a HEAD whose head was read" [ 400 ]
    (List.map fst (answers ~meths:[ "HEAD" ] c))

(* -- clients that leave -------------------------------------------------- *)

(* The time at which [wait] is cancelled in a request, when the client leaves
   at [leaves_at]. *)
let cancelled_at ?limits ~leaves_at respond wire =
  let cancelled = ref None in
  C.with_client ?limits
    (fun ~sleep r ->
      let wait () = Fun.protect Eio.Fiber.await_cancel ~finally:(fun () -> cancelled := Some ()) in
      respond ~sleep ~wait r)
  @@ fun c ->
  C.send c wire;
  c.sleep leaves_at;
  C.leave c;
  let closed = C.await_closed c in
  Alcotest.(check bool) "it was cancelled" true (Option.is_some !cancelled);
  closed, c

let clients_that_leave () =
  let check name ?(wire = C.request "/") ?(status = "-") respond =
    List.iter
      (fun leaves_at ->
        let closed, c = cancelled_at ~leaves_at respond wire in
        let name = Printf.sprintf "%s, after %gs" name leaves_at in
        if closed > Float.max leaves_at 1. +. latest then
          Alcotest.failf "%s: noticed at %gs" name closed;
        check_reports name c;
        let meth = if String.starts_with ~prefix:"POST" wire then "POST" else "GET" in
        check_endings name [ Printf.sprintf "%s / %s the client left" meth status ] c)
      [ 0.1; 10. ]
  in
  check "the handler waits" (fun ~sleep:_ ~wait _ -> wait ());
  check "the writer waits" ~status:"200" (fun ~sleep:_ ~wait _ ->
    C.stream (fun send -> send "a"; wait ()));
  check "the handler has read the body" ~wire:(post "hello") (fun ~sleep:_ ~wait r ->
    ignore (Body.to_string r.body); wait ());
  check "the body is there, and nobody has read it" ~wire:(post "hello") (fun ~sleep:_ ~wait _ ->
    wait ());
  check "the next request is there" ~wire:(C.request "/" ^ C.request "/") (fun ~sleep:_ ~wait _ ->
    wait ())

(* Its connection breaks in the middle of a response. *)
let connections_that_break () =
  let respond ~sleep _ = C.stream (fun send -> while true do send "a"; sleep 0.1 done) in
  C.with_client respond @@ fun c ->
  C.send c (C.request "/");
  c.sleep 0.55;
  C.break c;
  ignore (C.await_closed c);
  check_reports "it is no failure of the server" c;
  check_endings "it breaks" [ "GET / 200 the client left" ] c

(* [printf 'GET ...' | nc] ends its side at once. A response that comes soon
   enough reaches it. *)
let half_closed () =
  let respond ~sleep _ = sleep 0.5; C.text "ok" in
  C.with_client respond @@ fun c ->
  C.send c (C.request "/");
  C.leave c;
  ignore (C.await_closed c);
  check_answers "the response" [ (200, "ok") ] c

(* While a handler runs, a client can make the server hold no more than what
   fits into the buffer of its connection. *)
let sending_without_end () =
  let limits = { Limits.default with head_size = 1000 } in
  let respond ~sleep _ = sleep 20.; C.text "ok" in
  C.with_client ~limits respond @@ fun c ->
  let request = C.request "/" in
  C.send c request;
  for _ = 1 to 100 do C.send c (String.make 1000 'x') done;
  c.sleep 15.;
  let ahead = C.bytes_read c - String.length request in
  if ahead > limits.head_size then Alcotest.failf "%d bytes were read ahead" ahead;
  C.leave c;
  c.sleep 10.;
  Alcotest.(check string) "it is not taken for gone" "HTTP/1.1 200 OK"
    (String.sub (C.received c) 0 15);
  ignore (C.await_closed c)

(* -- work that goes on ---------------------------------------------------- *)

let forks () =
  let past_the_handler = 2. *. Limits.default.handler in
  let respond ~sleep (r : Application.request) =
    match r.target.path with
    | "/next" -> C.text "next"
    | "/fails" -> (
      match Eio.Promise.await (r.fork (fun () -> failwith secret)) with
      | Error (Failure why) when why = secret -> C.text "it failed"
      | Ok () | Error _ -> C.text "nobody knows")
    | _ ->
      let result = r.fork (fun () -> sleep past_the_handler; "b") in
      C.stream (fun send -> send "a"; send (Eio.Promise.await_exn result))
  in
  let c = exchange respond (C.request "/" ^ C.request "/fails" ^ next) in
  check_answers "the body waits for the result" [ (200, "ab"); (200, "it failed"); (200, "next") ] c;
  check_reports "work that goes on" c

let forks_that_are_cancelled () =
  let check name ~after_five_seconds respond =
    let cancelled = ref false in
    let respond ~sleep (r : Application.request) =
      let work () = Fun.protect Eio.Fiber.await_cancel ~finally:(fun () -> cancelled := true) in
      let (_ : unit Eio.Promise.or_exn) = r.fork work in
      respond ~sleep
    in
    C.with_client respond @@ fun c ->
    C.send c (C.request "/");
    c.sleep 5.;
    Alcotest.(check bool) name after_five_seconds !cancelled;
    C.leave c;
    if C.await_closed c > 5. +. 1. +. latest then Alcotest.failf "%s: nobody has noticed" name;
    Alcotest.(check bool) (name ^ ", and the client leaves") true !cancelled;
    check_reports name c
  in
  check "the response has been sent" ~after_five_seconds:true (fun ~sleep:_ -> C.text "ok");
  check "the handler still waits" ~after_five_seconds:false (fun ~sleep -> sleep 20.; C.text "ok")

let forks_that_do_not_stop () =
  let respond ~sleep (r : Application.request) =
    if r.target.path = "/next" then C.text "next"
    else begin
      let work () = Eio.Cancel.protect (fun () -> sleep 7.) in
      let (_ : unit Eio.Promise.or_exn) = r.fork work in
      C.text "ok"
    end
  in
  C.with_client respond @@ fun c ->
  C.send c (C.request "/" ^ next);
  c.sleep 6.;
  check_answers "the response goes out" [ (200, "ok") ] c;
  c.sleep 2.;
  check_answers "the next request waits for the work" [ (200, "ok"); (200, "next") ] c;
  check_reports "work that goes on" c

let a_fork_after_the_end () =
  let outcome = ref "nothing" in
  let respond ~sw ~sleep (r : Application.request) =
    Eio.Fiber.fork ~sw (fun () ->
      sleep 1.;
      outcome :=
        match Eio.Promise.await (r.fork (fun () -> "it runs")) with
        | Ok result -> result
        | Error _ -> "refused");
    C.text "ok"
  in
  C.with_client_and_switch respond @@ fun c ->
  C.send c (C.request "/");
  c.sleep 2.;
  check_answers "the response" [ (200, "ok") ] c;
  Alcotest.(check string) "nobody waits for ever" "refused" !outcome

(* -- stopping ------------------------------------------------------------ *)

(* It serves as before, but nobody shall begin another request on a connection
   that is about to be closed. *)
let leaving () =
  let answer_to_next c =
    C.send c (C.request "/" ^ C.request "/");
    ignore (C.await_closed c);
    c
  in
  C.with_client ok (fun c ->
    C.send c (C.request "/");
    c.sleep 10.;
    c.server_leaves ();
    c.sleep 10.;
    Alcotest.(check bool) "a connection between two requests stays" false (C.is_closed c);
    let c = answer_to_next c in
    check_answers "until its next response" [ (200, "ok"); (200, "ok") ] c;
    Alcotest.(check (list (option string))) "which says so" [ None; Some "close" ]
      (List.map (T.header "connection") (T.responses (C.received c))));
  C.with_client ok (fun c ->
    c.server_leaves ();
    c.sleep 20.;
    check_answers "a new connection has as much time as ever" [ (200, "ok") ] (answer_to_next c));
  C.with_client
    (fun ~sleep _ -> sleep 10.; C.text "ok")
    (fun c ->
      C.send c (C.request "/" ^ C.request "/");
      c.sleep 5.;
      c.server_leaves ();
      ignore (C.await_closed c);
      check_answers "a request gets its response" [ (200, "ok") ] c;
      Alcotest.(check (option string)) "the last one" (Some "close")
        (T.header "connection" (first c)));
  C.with_client ok (fun c ->
    C.send c (C.request "/");
    c.sleep 10.;
    c.finish ();
    c.server_leaves ();
    check_time "it does not turn back" 10. (C.await_closed c);
    check_answers "the only one" [ (200, "ok") ] c)

let finishing () =
  C.with_client ok (fun c ->
    C.send c (C.request "/");
    c.sleep 10.;
    c.finish ();
    check_time "a connection between two requests ends at once" 10. (C.await_closed c);
    check_answers "after its response" [ (200, "ok") ] c);
  C.with_client ok (fun c ->
    c.sleep 10.;
    c.finish ();
    c.sleep 1.;
    C.send c (C.request "/" ^ C.request "/");
    ignore (C.await_closed c);
    check_answers "a new connection may still send its first request" [ (200, "ok") ] c);
  C.with_client ok (fun c ->
    c.sleep 10.;
    c.finish ();
    check_time "but not at any time" (10. +. Limits.default.close) (C.await_closed c);
    Alcotest.(check string) "silently" "" (C.received c));
  C.with_client
    (fun ~sleep _ -> sleep 10.; C.text "ok")
    (fun c ->
      C.send c (C.request "/" ^ C.request "/");
      c.sleep 5.;
      c.finish ();
      ignore (C.await_closed c);
      check_answers "a request gets its response" [ (200, "ok") ] c;
      Alcotest.(check (option string)) "the last one" (Some "close")
        (T.header "connection" (first c)));
  (* Its head has promised that the connection goes on. *)
  C.with_client
    (fun ~sleep _ -> C.stream (fun send -> send "a"; sleep 10.; send "b"))
    (fun c ->
      C.send c (C.request "/");
      c.sleep 5.;
      c.finish ();
      check_time "nobody waits after a stream that had begun" 10. (C.await_closed c);
      check_answers "which is whole" [ (200, "ab") ] c)

(* -- upgrades ------------------------------------------------------------- *)

let upgrade run : Kirin_http.Response.t =
  {
    status = `Switching_protocols;
    headers = Http.Header.of_list [ ("Upgrade", "echo"); ("Connection", "Upgrade") ];
    body = Upgrade run;
  }

let upgraded () =
  let run { Kirin_http.Response.flow; _ } =
    let r = Eio.Buf_read.of_flow ~max_size:1000 flow in
    let rec go () =
      match Eio.Buf_read.line r with
      | "bye" -> Eio.Flow.copy_string "bye\n" flow
      | line -> Eio.Flow.copy_string (String.uppercase_ascii line ^ "\n") flow; go ()
    in
    go ()
  in
  C.with_client (fun ~sleep:_ _ -> upgrade run) @@ fun c ->
  (* The first words of the new protocol come together with the request. *)
  C.send c (C.request "/" ^ "one\ntw");
  c.sleep 100.;
  C.send c "o\n";
  c.sleep 100.;
  C.send c "bye\nand more";
  ignore (C.await_closed c);
  let received = C.received c in
  let head = "HTTP/1.1 101 Switching Protocols\r\nUpgrade: echo\r\nconnection: upgrade\r\n" in
  Alcotest.(check string) "the head" head (String.sub received 0 (String.length head));
  let start = Option.get (T.find_from received "\r\n\r\n" 0) + 4 in
  Alcotest.(check string) "the protocol" "ONE\nTWO\nbye\n"
    (String.sub received start (String.length received - start));
  check_reports "an upgrade" c;
  check_endings "an upgrade" [ "GET / 101 whole" ] c;
  Alcotest.(check (list int)) "with what the protocol sent" [ String.length received ] (sent c)

let upgrades_that_end () =
  C.with_client
    (fun ~sleep:_ _ -> upgrade (fun { flow; _ } -> ignore (Eio.Flow.read_all flow)))
    (fun c ->
      C.send c (C.request "/" ^ "hello");
      c.sleep 50.;
      C.leave c;
      check_time "the protocol sees the end itself" 50. (C.await_closed c);
      check_reports "the client leaves" c);
  (* By then the server has listened for the end of the connection. *)
  let read_to_its_end = ref None in
  let respond ~sleep _ =
    sleep 5.;
    upgrade (fun { flow; _ } ->
      let words = Eio.Flow.read_all flow in
      sleep 5.;
      read_to_its_end := Some words)
  in
  C.with_client respond (fun c ->
    C.send c (C.request "/");
    c.sleep 10.;
    C.send c "hello";
    c.sleep 10.;
    C.leave c;
    check_time "the protocol may go on after the client has left" 25. (C.await_closed c);
    Alcotest.(check (option string)) "it got everything" (Some "hello") !read_to_its_end);
  let c = exchange (fun ~sleep:_ _ -> upgrade ignore) (announce 5 ^ "he") in
  Alcotest.(check (list int)) "not while the body is unread" [ 500 ] (List.map fst (answers c))

(* What the client has received after the head of the response. *)
let after_the_head c =
  let received = C.received c in
  let start = Option.get (T.find_from received "\r\n\r\n" 0) + 4 in
  String.sub received start (String.length received - start)

let upgrades_when_the_server_stops () =
  let run { Kirin_http.Response.flow; stopping; _ } =
    Eio.Promise.await stopping;
    Eio.Flow.copy_string "bye" flow
  in
  C.with_client
    (fun ~sleep:_ _ -> upgrade run)
    (fun c ->
      C.send c (C.request "/");
      c.sleep 1000.;
      Alcotest.(check string) "nothing before" "" (after_the_head c);
      c.finish ();
      ignore (C.await_closed c);
      Alcotest.(check string) "the protocol says goodbye" "bye" (after_the_head c);
      check_reports "a stop" c);
  C.with_client
    (fun ~sleep _ -> sleep 10.; upgrade run)
    (fun c ->
      C.send c (C.request "/");
      c.sleep 5.;
      c.finish ();
      ignore (C.await_closed c);
      Alcotest.(check string) "it began after the stop" "bye" (after_the_head c))

let upgrades_that_fail () =
  let check name ?(failures = []) ?(troubles = []) ?(room = max_int) ~received ~ending run =
    C.with_client (fun ~sleep _ -> upgrade (run ~sleep)) @@ fun c ->
    C.send c (C.request "/");
    c.sleep 1.;
    C.take_only c room;
    (* More than the server has read when it ends. *)
    C.send c "hello";
    ignore (C.await_closed c);
    Alcotest.(check string) (name ^ ": received") received (after_the_head c);
    (* A reset would take back what the client has not read yet. *)
    Alcotest.(check bool) (name ^ ": reset") false c.was_reset;
    Alcotest.(check bool) (name ^ ": the server ends its side") true
      (Option.is_some (C.ended_at c));
    check_reports name ~failures ~troubles c;
    check_endings name [ "GET / 101 " ^ ending ] c
  in
  let say s { Kirin_http.Response.flow; _ } = Eio.Flow.copy_string s flow in
  check "it raises" ~received:"partial" ~ending:"cut"
    ~troubles:[ Printexc.to_string (Failure secret) ]
    (fun ~sleep connection -> sleep 2.; say "partial" connection; failwith secret);
  check "the client takes nothing" ~room:0 ~received:"" ~ending:"stalled"
    (fun ~sleep connection -> sleep 2.; say "lost" connection);
  (* A protocol can have an opinion of its own about that. *)
  check "the protocol goes on" ~room:0 ~received:"" ~ending:"stalled"
    (fun ~sleep connection -> sleep 2.; try say "lost" connection with Output.Failed _ -> ());
  check "the protocol goes on and fails" ~room:0 ~received:"" ~ending:"stalled"
    ~troubles:[ Printexc.to_string (Failure secret) ]
    (fun ~sleep connection ->
      sleep 2.;
      (try say "lost" connection with Output.Failed _ -> ());
      failwith secret)

(* -- streams with several fibers ------------------------------------------ *)

let sends_do_not_mix () =
  let part c = String.make 100_000 c in
  let respond ~sleep:_ _ =
    C.stream (fun send ->
      Eio.Fiber.both
        (fun () -> for _ = 1 to 3 do send (part 'a') done)
        (fun () -> for _ = 1 to 3 do send (part 'b') done))
  in
  C.with_client respond @@ fun c ->
  C.take_only c 0;
  C.send c (C.request ~headers:C.close "/");
  while not (C.is_closed c) do
    C.take_only c 30_000;
    c.sleep 1.
  done;
  let body = T.body (first c) in
  Alcotest.(check int) "all of it" 600_000 (String.length body);
  let rec parts from =
    if from < String.length body then begin
      Alcotest.(check bool) "one after the other" true
        (String.sub body from 100_000 = part body.[from]);
      parts (from + 100_000)
    end
  in
  parts 0

(* A fiber that outlives the writer still holds [send]. *)
let send_after_the_end () =
  C.with_client_and_switch (fun ~sw ~sleep (r : Application.request) ->
      if r.target.path = "/next" then (sleep 5.; C.text "next")
      else
        C.stream (fun send ->
          send "a";
          Eio.Fiber.fork_daemon ~sw (fun () ->
            sleep 2.;
            (match send "late" with
             | () -> Alcotest.fail "it was sent"
             | exception Invalid_argument _ -> ());
            `Stop_daemon)))
  @@ fun c ->
  C.send c (C.request "/" ^ next);
  ignore (C.await_closed c);
  check_answers "the next response is whole" [ (200, "a"); (200, "next") ] c

(* -- what there is to say in the end --------------------------------------- *)

(* The time of a request is that of its response too, to the last byte. *)
let durations () =
  let check name ~expected respond send =
    C.with_client respond @@ fun c ->
    c.sleep 7.;
    send c;
    ignore (C.await_closed c);
    Alcotest.(check (list (float 1.))) name expected (seconds c)
  in
  let send_whole wire c = C.send c wire in
  let last = C.request ~headers:C.close "/" in
  check "the handler" ~expected:[ 20. ] (fun ~sleep _ -> sleep 20.; C.text "ok") (send_whole last);
  check "the stream" ~expected:[ 3600. ]
    (fun ~sleep _ -> C.stream (fun send -> send "a"; sleep 3600.))
    (send_whole last);
  check "the upgraded protocol" ~expected:[ 3600. ]
    (fun ~sleep _ -> upgrade (fun _ -> sleep 3600.))
    (send_whole last);
  check "the head of the request" ~expected:[ 5. ] ok (fun c ->
    C.send c "GET / HTTP/1.1\r\n";
    c.sleep 5.;
    C.send c "Host: t\r\nConnection: close\r\n\r\n");
  check "a head that never ends" ~expected:[ Limits.default.head ] ok (send_whole "GET /");
  check "not the time between two requests" ~expected:[ 0.; 0. ] ok (fun c ->
    C.send c (C.request "/");
    c.sleep 30.;
    C.send c last)

(* When the response has left, the server still waits for the rest of the request. What
   happens then changes nothing about the response. *)
let after_a_response () =
  let respond ~sleep:_ _ = C.stream (fun send -> send "ok") in
  let check name happens =
    C.with_client respond @@ fun c ->
    C.send c (announce 5);
    c.sleep 1.5;
    happens c;
    ignore (C.await_closed c : float);
    check_answers name [ (200, "ok") ] c;
    check_endings name [ "POST / 200 whole" ] c;
    Alcotest.(check (list (float 0.1))) (name ^ ": how long it took") [ 0. ] (seconds c)
  in
  check "the rest does not come" ignore;
  check "the client leaves" C.leave;
  check "the server is cancelled" (fun c -> c.cancel ())

(* A response that waits for its turn counts from then on. *)
let one_after_the_other () =
  let respond ~sleep _ = sleep 10.; C.text "ok" in
  let c = exchange respond (C.request "/a" ^ C.request ~headers:C.close "/b") in
  check_endings "both" [ "GET /a 200 whole"; "GET /b 200 whole" ] c;
  Alcotest.(check (list (float 1.))) "each for itself" [ 10.; 10. ] (seconds c);
  Alcotest.(check int) "together they are what the client got" (String.length (C.received c))
    (List.fold_left ( + ) 0 (sent c))

let requests_without_a_handler () =
  let check name expected wire = check_endings name expected (exchange ok wire) in
  check "malformed" [ "? 400 whole" ] "nonsense\r\n\r\n";
  check "slow" [ "? 408 whole" ] "GET /";
  check "two lengths" [ "GET / 400 whole" ]
    "GET / HTTP/1.1\r\nHost: t\r\nContent-Length: 1\r\nContent-Length: 1\r\n\r\n";
  check "OPTIONS *" [ "OPTIONS * 200 whole" ] (C.request ~meth:"OPTIONS" ~headers:C.close "*");
  (* A client that thinks better of it has not asked for anything. *)
  let check_none name send =
    C.with_client ok @@ fun c ->
    send c;
    C.leave c;
    ignore (C.await_closed c);
    check_endings name [] c
  in
  check_none "nothing was sent" ignore;
  check_none "half a head" (fun c -> C.send c "GET / HTTP/1.1\r\n")

(* Each response passes here, whoever has made it. *)
let the_last_word () =
  let mark (response : Kirin_http.Response.t) =
    { response with headers = Http.Header.add response.headers "x-mark" "m" }
  in
  let check name ?on_failure respond wire =
    C.with_client ~amend:mark ?on_failure respond @@ fun c ->
    C.send c wire;
    ignore (C.await_closed c);
    Alcotest.(check (option string)) name (Some "m") (T.header "x-mark" (first c))
  in
  let last = C.request ~headers:C.close "/" in
  let fails ~sleep:_ _ = failwith secret in
  check "of a handler" ok last;
  check "of on_failure" fails last;
  check "the status alone" fails last ~on_failure:(fun _ _ -> failwith "again");
  check "to a malformed request" ok "nonsense\r\n\r\n";
  check "to OPTIONS *" ok (C.request ~meth:"OPTIONS" ~headers:C.close "*")

(* What is bound around a request is there in all that belongs to it. *)
let around_a_request () =
  let key = Eio.Fiber.create_key () and seen = ref [] in
  let see what = seen := (what, Eio.Fiber.get key) :: !seen in
  Eio_mock.Backend.run_full @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env and mono_clock = Eio.Stdenv.mono_clock env in
  let net = Kirin_testing.create ~sw ~env () in
  let respond (r : Application.request) =
    see "respond";
    match r.target.path with
    | "/stream" -> C.stream (fun _ -> see "writer"; failwith secret)
    | "/upgrade" -> upgrade (fun _ -> see "upgraded"; failwith secret)
    | _ -> failwith secret
  in
  let application =
    {
      Application.respond;
      on_failure = (fun _ _ -> see "on_failure"; C.text "sorry");
      amend = (fun response -> see "amend"; response);
      report = (fun _ _ -> see "report");
      on_finished = (fun _ _ -> see "on_finished");
    }
  in
  let count = ref 0 and leaving, _ = Eio.Promise.create () in
  let shared =
    Connection.share ~sw ~limits:Limits.default ~load:(C.any_load ()) ~leaving ~clock ~mono_clock
      ~http2:false
      (fun ~peer:_ serve ->
        incr count;
        Eio.Fiber.with_binding key !count (fun () -> serve application))
  in
  let check name wire expected =
    seen := [];
    count := 0;
    let c = C.create net in
    C.send c wire;
    C.leave c;
    Result.get_ok (Connection.serve shared ~peer:C.peer ~reset:ignore c.flow);
    let expected = List.map (fun (what, number) -> (what, Some number)) expected in
    Alcotest.(check (list (pair string (option int)))) name expected (List.rev !seen)
  in
  check "two requests" (C.request "/a" ^ C.request "/b")
    (List.concat_map
       (fun n -> [ ("respond", n); ("on_failure", n); ("amend", n); ("on_finished", n) ])
       [ 1; 2 ]);
  check "a stream" (C.request "/stream")
    [ ("respond", 1); ("amend", 1); ("writer", 1); ("on_failure", 1); ("amend", 1); ("on_finished", 1) ];
  check "an upgrade" (C.request "/upgrade")
    [ ("respond", 1); ("amend", 1); ("upgraded", 1); ("report", 1); ("on_finished", 1) ];
  check "a malformed one" "nonsense\r\n\r\n" [ ("on_failure", 1); ("amend", 1); ("on_finished", 1) ]

(* -- anything ------------------------------------------------------------- *)

type reads = All | Nothing | Some_bytes of int
type answer = Text of string | Sized_stream of string list | Chunks of string list

type plan = {
  meth : string;
  sent : [ `None | `Sized of string | `Chunked of string list ];
  reads : reads;
  answer : answer;
}

let contents = function `None -> "" | `Sized s -> s | `Chunked l -> String.concat "" l

let wire_of plan ~number ~last =
  let target = "/" ^ string_of_int number in
  let headers = if last then C.close else [] in
  match plan.sent with
  | `None -> C.request ~meth:plan.meth ~headers target
  | `Sized body -> C.request ~meth:plan.meth ~headers ~body target
  | `Chunked chunks ->
    C.request ~meth:plan.meth ~headers:(transfer_chunked :: headers) target
    ^ chunked (List.filter (( <> ) "") chunks)

let gen_plan =
  QCheck2.Gen.(
    let text = string_size ~gen:printable (int_range 0 300) in
    let texts = list_size (int_range 0 5) text in
    let* meth = Wire.one_of [ "GET"; "POST"; "HEAD"; "PUT"; "DELETE"; "X" ] in
    let* sent =
      oneof [ pure `None; map (fun s -> `Sized s) text; map (fun l -> `Chunked l) texts ]
    in
    let* reads = oneof [ pure All; pure Nothing; map (fun n -> Some_bytes n) (int_range 1 200) ] in
    let* answer =
      oneof
        [ map (fun s -> Text s) text; map (fun l -> Sized_stream l) texts;
          map (fun l -> Chunks l) texts ]
    in
    pure { meth; sent; reads; answer })

let respond_as plans ~sleep:_ (r : Application.request) =
  let plan = plans.(int_of_string (String.sub r.target.path 1 (String.length r.target.path - 1))) in
  let body = contents plan.sent in
  (match plan.reads with
   | Nothing -> ()
   | All -> if Body.to_string r.body <> body then failwith "wrong body"
   | Some_bytes n -> (
       match read_some r.body n with
       | s -> if not (String.starts_with ~prefix:s body) then failwith "wrong bytes"
       | exception End_of_file -> if body <> "" then failwith "no bytes"));
  match plan.answer with
  | Text s -> C.text s
  | Sized_stream l -> C.stream ~length:(String.length (String.concat "" l)) (send_all l)
  | Chunks l -> C.stream (send_all l)

(* Whatever the requests are, and however their bytes arrive, the client finds
   its responses where they belong. *)
let any_requests =
  QCheck2.Test.make ~name:"any requests, in any pieces" ~count:500
    QCheck2.Gen.(
      pair (list_size (int_range 1 6) gen_plan) (list_size (int_range 0 20) (int_range 0 4000)))
    (fun (plans, cuts) ->
      let last = List.length plans - 1 in
      let wire =
        String.concat "" (List.mapi (fun i p -> wire_of p ~number:i ~last:(i = last)) plans)
      in
      let c = exchange ~cuts (respond_as (Array.of_list plans)) wire in
      let expected p =
        ( 200,
          if p.meth = "HEAD" then ""
          else match p.answer with Text s -> s | Sized_stream l | Chunks l -> String.concat "" l )
      in
      let ended i p = Printf.sprintf "%s /%d 200 whole" p.meth i in
      answers ~meths:(List.map (fun p -> p.meth) plans) c = List.map expected plans
      && c.failures = [] && c.troubles = []
      && C.endings c = List.mapi ended plans
      && List.fold_left ( + ) 0 (sent c) = String.length (C.received c))

let tests =
  [
    Alcotest.test_case "every byte of a response" `Quick every_byte;
    Alcotest.test_case "status lines" `Quick status_lines;
    Alcotest.test_case "one request after another" `Quick one_after_another;
    Alcotest.test_case "whether the connection goes on" `Quick whether_it_goes_on;
    Alcotest.test_case "where a response ends" `Quick framing;
    Alcotest.test_case "the length in a response to HEAD" `Quick length_of_head_responses;
    Alcotest.test_case "the date" `Quick the_date;
    Alcotest.test_case "OPTIONS *" `Quick options_for_the_server;
    Alcotest.test_case "what a handler leaves of a body" `Quick what_a_handler_leaves;
    Alcotest.test_case "too much is left" `Quick too_much_is_left;
    Alcotest.test_case "the rest never comes" `Quick the_rest_never_comes;
    Alcotest.test_case "reading while writing" `Quick echoed;
    Alcotest.test_case "100 Continue" `Quick the_go_ahead;
    Alcotest.test_case "100 Continue is lost" `Quick the_go_ahead_is_lost;
    Alcotest.test_case "the second request" `Quick the_second_request;
    Alcotest.test_case "bodies that fail" `Quick bodies_that_fail;
    Alcotest.test_case "slow bodies" `Quick slow_bodies;
    Alcotest.test_case "a slow reader" `Quick slow_reader;
    Alcotest.test_case "idle connections" `Quick idle;
    Alcotest.test_case "a slow head" `Quick slow_head;
    Alcotest.test_case "slow handlers" `Quick slow_handlers;
    Alcotest.test_case "time for a part" `Quick time_for_a_part;
    Alcotest.test_case "time for a writer" `Quick time_for_a_writer;
    Alcotest.test_case "a slow body for a part" `Quick a_slow_body_for_a_part;
    Alcotest.test_case "stalled clients" `Quick stalled_clients;
    Alcotest.test_case "slow clients" `Quick slow_clients;
    Alcotest.test_case "handlers that fail" `Quick failing_handlers;
    Alcotest.test_case "failures of on_failure" `Quick failing_failures;
    Alcotest.test_case "responses that are cut" `Quick cut_responses;
    Alcotest.test_case "sends that are cancelled" `Quick interrupted_sends;
    Alcotest.test_case "servers that are cancelled" `Quick cancelled_servers;
    Alcotest.test_case "how a connection ends" `Quick how_it_ends;
    Alcotest.test_case "short limits" `Quick short_limits;
    Alcotest.test_case "malformed requests" `Quick malformed_requests;
    Alcotest.test_case "refusals that fail" `Quick failing_refusals;
    Alcotest.test_case "clients that leave" `Quick clients_that_leave;
    Alcotest.test_case "connections that break" `Quick connections_that_break;
    Alcotest.test_case "half-closed connections" `Quick half_closed;
    Alcotest.test_case "sending without end" `Quick sending_without_end;
    Alcotest.test_case "leaving" `Quick leaving;
    Alcotest.test_case "work that goes on" `Quick forks;
    Alcotest.test_case "work that is cancelled" `Quick forks_that_are_cancelled;
    Alcotest.test_case "work that does not stop" `Quick forks_that_do_not_stop;
    Alcotest.test_case "work that begins too late" `Quick a_fork_after_the_end;
    Alcotest.test_case "finishing" `Quick finishing;
    Alcotest.test_case "upgrades" `Quick upgraded;
    Alcotest.test_case "upgrades that end" `Quick upgrades_that_end;
    Alcotest.test_case "upgrades when the server stops" `Quick upgrades_when_the_server_stops;
    Alcotest.test_case "upgrades that fail" `Quick upgrades_that_fail;
    Alcotest.test_case "sends of two fibers" `Quick sends_do_not_mix;
    Alcotest.test_case "a send after the end" `Quick send_after_the_end;
    Alcotest.test_case "how long it took" `Quick durations;
    Alcotest.test_case "after a response" `Quick after_a_response;
    Alcotest.test_case "how long each of two took" `Quick one_after_the_other;
    Alcotest.test_case "requests without a handler" `Quick requests_without_a_handler;
    Alcotest.test_case "the last word on a response" `Quick the_last_word;
    Alcotest.test_case "around a request" `Quick around_a_request;
    QCheck_alcotest.to_alcotest any_requests;
  ]
