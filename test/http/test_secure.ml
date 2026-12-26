(* A connection with TLS, where the handshake is what a test says, and nothing is
   encrypted. test/tls has the real one. *)

module C = Test_client
module T = Test_responses
module Application = Kirin_http.Application
module Limits = Kirin_http.Limits
module Secure = Kirin_http.Secure

let check_time = Test_connection.check_time
let check_answers = Test_connection.check_answers
let ok ~sleep:_ _ = C.text "ok"
let { Limits.head; idle; close; write; _ } = Limits.default
let reset = Eio.Net.err (Connection_reset Eio_mock.Simulated_failure)

(* The protocol. A client without TLS may begin with HTTP/2 because it knows that the server
   can do it. With TLS both have to agree on that (RFC 9113 §3.2). *)
let protocols () =
  let offers = ref [] in
  let agreed_on protocol =
    let agree ~protocols =
      offers := protocols :: !offers;
      fun flow -> Ok { Secure.flow; protocol }
    in
    { (C.agreed protocol) with agree }
  in
  let check name ~http2 protocol ~offered wire expected =
    offers := [];
    let get connect =
      let c = connect () in
      C.send c wire;
      ignore (C.await_closed c : float);
      Alcotest.(check (list int)) name [ expected ] (List.map fst (Test_connection.answers c))
    in
    C.with_clients ~secure:(agreed_on protocol) ~http2 (fun ~sw:_ -> ok) (fun connect ->
      get connect;
      get connect);
    Alcotest.(check (list (list string))) (name ^ ": what the server can do") [ offered ] !offers
  in
  let request = C.request ~headers:C.close "/" in
  let both = [ "h2"; "http/1.1" ] in
  check "a server without HTTP/2" ~http2:false None ~offered:[ "http/1.1" ] request 200;
  check "HTTP/1.1 was chosen" ~http2:true (Some "http/1.1") ~offered:both request 200;
  check "nobody has chosen" ~http2:true None ~offered:both request 200;
  check "HTTP/2, but it was not chosen" ~http2:true None ~offered:both Test_http2.preface 505

let what_an_application_sees () =
  let respond ~sleep:_ (r : Application.request) = C.text (string_of_bool r.is_secure) in
  let check name ?secure expected =
    C.with_client ?secure respond @@ fun c ->
    C.send c (C.request ~headers:C.close "/");
    ignore (C.await_closed c : float);
    check_answers name [ (200, expected) ] c
  in
  check "without TLS" "false";
  check "with TLS" ~secure:(C.agreed None) "true"

(* Failures *)

let check_not_secured name expected (c : C.t) =
  Alcotest.(check (option string)) (name ^ ": why") (Some expected)
    (Option.map (Fmt.to_to_string Secure.pp_failure) c.not_secured);
  Alcotest.(check (list string)) (name ^ ": there was no request") [] (C.endings c)

let no_tls () =
  let ask fn = C.with_client ~secure:(C.secure (fun _ -> Error Secure.Not_secure)) ok fn in
  ask (fun c ->
    C.send c (C.request "/");
    c.sleep 1.;
    check_answers "the client is told"
      [ (400, "This port speaks HTTPS, and this was HTTP without TLS.\n") ] c;
    Alcotest.(check (option string)) "that was all" (Some "close")
      (T.header "connection" (Test_connection.first c));
    Alcotest.(check (option (float 0.))) "the server ends its side" (Some 0.) c.shut_down_at;
    Alcotest.(check bool) "the client can still read it" false (C.is_closed c);
    C.leave c;
    check_time "the client leaves" 1. (C.await_closed c);
    check_not_secured "no TLS" "the client does not speak TLS" c);
  ask (fun c -> check_time "a client that stays" close (C.await_closed c));
  ask (fun c ->
    C.take_only c 0;
    check_time "a client that takes nothing" write (C.await_closed c);
    Alcotest.(check string) "it got nothing" "" (C.received c))

let in_time () =
  let silent = C.secure (fun _ -> Eio.Fiber.await_cancel ()) in
  let check_ended name at c =
    check_time name at (C.await_closed c);
    check_not_secured name "the handshake took too long" c;
    Alcotest.(check string) (name ^ ": nothing is sent") "" (C.received c)
  in
  C.with_client ~secure:silent ok (check_ended "a silent client" head);
  C.with_client ~secure:silent ok (fun c ->
    c.sleep 1.;
    c.finish ();
    check_ended "the server stops" (1. +. close) c);
  C.with_clients ~secure:silent (fun ~sw:_ -> ok) (fun connect ->
    (connect ()).finish ();
    check_ended "it has stopped already" close (connect ()))

let refused () =
  let check name agree expected =
    C.with_client ~secure:(C.secure agree) ok @@ fun c ->
    check_time name 0. (C.await_closed c);
    check_not_secured name expected c;
    Alcotest.(check string) (name ^ ": nothing is sent") "" (C.received c)
  in
  check "one side refuses" (fun _ -> Error (Refused "no protocol")) "no protocol";
  check "the client leaves" (fun _ -> Error Ended) "the client left during the handshake";
  check "the connection breaks" (fun _ -> raise reset) "the client left during the handshake"

(* The end. Without a goodbye the client knows that something is missing. *)

let goodbyes () =
  let check name ?(respond = ok) ?(is_reset = false) ~goodbye ~closed act =
    C.with_client ~secure:(C.agreed None) respond @@ fun c ->
    act c;
    check_time name closed (C.await_closed c);
    Alcotest.(check (option (float 1.))) (name ^ ": the goodbye") goodbye c.shut_down_at;
    Alcotest.(check bool) (name ^ ": the reset") is_reset c.was_reset
  in
  let ask ?version ?headers () c = C.send c (C.request ?version ?headers "/") in
  let breaks ~sleep:_ _ = C.stream (fun send -> send "partial"; failwith "a defect") in
  check "the last response" (ask ~headers:C.close ()) ~goodbye:(Some 0.) ~closed:0.;
  check "the client may still be sending" (ask ()) ~goodbye:(Some 0.) ~closed:close
    ~respond:(fun ~sleep:_ _ -> C.text ~headers:C.close "ok");
  check "the client leaves" C.leave ~goodbye:(Some 0.) ~closed:0.;
  check "nobody asks" ignore ~goodbye:(Some idle) ~closed:idle;
  check "half of the chunks" (ask ()) ~respond:breaks ~goodbye:(Some 0.) ~closed:0.;
  (* This body ends with the connection. *)
  check "half of a body without a length" (ask ~version:"1.0" ()) ~respond:breaks ~goodbye:None
    ~closed:0. ~is_reset:true;
  check "a client that takes nothing" ~goodbye:None ~closed:write (fun c ->
    C.take_only c 0;
    ask () c);
  check "a server that is cancelled" ~goodbye:None ~closed:5. (fun c ->
    ask () c;
    c.sleep 5.;
    c.cancel ())
    ~respond:(fun ~sleep _ -> sleep 10.; C.text "ok")

let nobody_hears_it () =
  let check name shutdown ~closed =
    C.with_client ~secure:(C.deaf shutdown) ok @@ fun c ->
    C.send c (C.request ~headers:C.close "/");
    check_time name closed (C.await_closed c);
    check_answers name [ (200, "ok") ] c
  in
  check "the client takes nothing" Eio.Fiber.await_cancel ~closed:close;
  check "the client has gone" (fun () -> raise reset) ~closed:0.

(* An upgraded protocol says goodbye itself. The connection does it too, before and after it
   waits for the end of the client. *)
let nobody_hears_a_protocol () =
  let run { Kirin_http.Response.flow; _ } =
    Eio.Flow.copy_string "bye" flow;
    Eio.Flow.shutdown flow `Send
  in
  C.with_client ~secure:(C.deaf Eio.Fiber.await_cancel)
    (fun ~sleep:_ _ -> Test_connection.upgrade run)
  @@ fun c ->
  C.send c (C.request "/");
  check_time "the client takes nothing" (3. *. close) (C.await_closed c);
  Test_connection.check_endings "it was a whole response" [ "GET / 101 whole" ] c

let case name fn = Alcotest.test_case name `Quick fn

let tests =
  [
    case "the protocol" protocols;
    case "what an application sees" what_an_application_sees;
    case "HTTP without TLS" no_tls;
    case "a handshake in time" in_time;
    case "a handshake that fails" refused;
    case "a protocol whose goodbye nobody hears" nobody_hears_a_protocol;
    case "goodbyes" goodbyes;
    case "a goodbye that nobody hears" nobody_hears_it;
  ]
