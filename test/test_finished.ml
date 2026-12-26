(* What a server says of each request when it is over. *)

module C = Test_client
module F = Test_frames
module Finished = Kirin.Finished
module Limits = Kirin.Limits
module Logger = Kirin.Logger
module Request = Kirin.Request
module Response = Kirin.Response
module S = Test_served
module T = Test_responses

let check = Alcotest.check
let last ?(headers = []) ?meth ?body target = C.request ?meth ?body ~headers:(C.close @ headers) target
let body_size = 10

let limits = { Limits.default with body_size; handler = 10.; write = 10. }

(* A configuration, and the requests that are over, the first one first. *)
let watch ?(limits = limits) () =
  let seen = ref [] in
  let on_finished request =
    (* It may wait, also when the server has been cancelled. *)
    Eio.Fiber.yield ();
    seen := request :: !seen
  in
  ({ Kirin.default_config with limits; on_finished }, fun () -> List.rev !seen)

let value name request =
  match List.assoc_opt name (Finished.fields request) with
  | None -> "-"
  | Some (`String text) -> text
  | Some value -> Yojson.Safe.to_string value

let summary request =
  String.concat " "
    (List.map
       (fun name -> value name request)
       [ "method"; "path"; "route"; "status"; "ending"; "refused" ])

let check_seen name expected seen =
  check Alcotest.(list string) name expected (List.map summary (seen ()))

let big = String.make 1_000_000 'x'

let routes ~sleep =
  let stream write = fun _ -> Response.stream write in
  Kirin.router
    [
      Kirin.get "/item/:id" (fun _ -> Kirin.text "ok");
      Kirin.get "/conflict" (fun _ -> Kirin.problem `Conflict ~detail:"taken");
      Kirin.get "/raises" (fun _ -> failwith "a defect");
      Kirin.get "/slow" (fun _ -> sleep 1000.; Kirin.text "late");
      Kirin.get "/hour" (stream (fun send -> send "a"; sleep 3600.; send "b"));
      Kirin.get "/cut" (stream (fun send -> send "a"; sleep 2.; failwith "a defect"));
      Kirin.get "/big" (fun _ -> Kirin.text big);
      Kirin.post "/length" (fun req -> Kirin.text (string_of_int (String.length (Request.body req))));
    ]

(* -- One for each request --------------------------------------------------- *)

let every_request () =
  let check_one wire expected =
    let config, seen = watch () in
    let received = S.exchange ~config routes wire in
    check_seen expected [ expected ] seen;
    let request = List.hd (seen ()) in
    check Alcotest.int (expected ^ ": bytes") (String.length received) request.sent;
    check Alcotest.bool (expected ^ ": the id") true (T.contains received request.id)
  in
  check_one (last "/item/7?token=secret") "GET /item/7 /item/:id 200 whole -";
  check_one (last ~meth:"HEAD" "/item/7") "HEAD /item/7 /item/:id 200 whole -";
  check_one (last "/nothing") "GET /nothing - 404 whole -";
  check_one (last "/conflict") "GET /conflict /conflict 409 whole -";
  check_one (last "/raises") "GET /raises /raises 500 whole -";
  check_one (last "/slow") "GET /slow /slow 504 whole -";
  check_one (last "/hour") "GET /hour /hour 200 whole -";
  check_one (last "/cut") "GET /cut /cut 200 cut -";
  check_one (last ~meth:"OPTIONS" "*") "OPTIONS * - 200 whole -";
  (* What the client did wrong. *)
  check_one
    (last ~meth:"POST" ~body:(String.make (body_size + 1) 'x') "/length")
    "POST /length /length 413 whole the body is longer than 10 bytes";
  check_one
    (last ~meth:"POST" ~headers:[ ("Content-Length", "x") ] "/length")
    "POST /length - 400 whole Content-Length is repeated or is not a number";
  check_one "nonsense\r\n\r\n" "- - - 400 whole malformed request line";
  check_one "GET / HTTP/1.1\r\n" "- - - 408 whole the head of the request did not arrive in time"

let one_after_the_other () =
  let config, seen = watch () in
  let wire = C.request "/item/1" ^ C.request "/nothing" ^ last "/item/2" in
  let received = S.exchange ~config routes wire in
  check_seen "in order"
    [ "GET /item/1 /item/:id 200 whole -"; "GET /nothing - 404 whole -";
      "GET /item/2 /item/:id 200 whole -" ]
    seen;
  check Alcotest.int "all bytes" (String.length received)
    (List.fold_left (fun sum { Finished.sent; _ } -> sum + sent) 0 (seen ()));
  check
    Alcotest.(list (option string))
    "the ids"
    (List.map (T.header "x-request-id") (T.responses received))
    (List.map (fun { Finished.id; _ } -> Some id) (seen ()))

(* A connection on which nobody has asked for anything is no request. *)
let no_request () =
  let config, seen = watch () in
  S.with_server ~config routes (fun { connect; _ } ->
    let silent = connect () and gone = connect () and in_the_head = connect () in
    C.leave gone;
    C.send in_the_head "GET / HT";
    C.leave in_the_head;
    List.iter (fun c -> ignore (C.await_closed c : float)) [ silent; gone; in_the_head ]);
  check_seen "nothing" [] seen

let who_and_when () =
  let config, seen = watch () in
  let proxy = "10.0.0.7" in
  let routes ~sleep = Kirin.behind_proxies [ proxy ] (routes ~sleep) in
  S.with_server ~config routes
    ~peer:(`Tcp (Option.get (Kirin.Ip.parse proxy), 4000))
    (fun { connect; sleep; _ } ->
      let c = connect () in
      C.send c (C.request ~headers:[ ("X-Forwarded-For", "192.0.2.1") ] "/item/1");
      (* The time begins with the first byte, not with the connection. *)
      sleep 5.;
      C.send c "GET /hour HTTP/1.1\r\n";
      sleep 3.;
      C.send c "Host: t\r\nConnection: close\r\n\r\n";
      ignore (C.await_closed c : float));
  check
    Alcotest.(list (pair string string))
    "the client, and the seconds"
    [ ("192.0.2.1", "0.0"); (proxy, "3603.0") ]
    (List.map (fun request -> (value "client" request, value "seconds" request)) (seen ()))

let not_the_whole_response () =
  let check_one ?(before = ignore) ?(meanwhile = ignore) target expected =
    let config, seen = watch () in
    let received =
      S.with_server ~config routes (fun { connect; sleep; _ } ->
        let c = connect () in
        before c;
        C.send c (C.request target);
        sleep 5.;
        meanwhile c;
        ignore (C.await_closed c : float);
        C.received c)
    in
    check_seen expected [ expected ] seen;
    check Alcotest.int (expected ^ ": bytes") (String.length received) (List.hd (seen ())).sent
  in
  check_one "/hour" ~meanwhile:C.leave "GET /hour /hour 200 client_left -";
  check_one "/slow" ~meanwhile:C.leave "GET /slow /slow - client_left -";
  check_one "/big" ~before:(fun c -> C.take_only c 1000) "GET /big /big 200 stalled -"

exception Enough

let a_server_that_is_cancelled () =
  let config, seen = watch () in
  (match
     S.with_server ~config routes (fun { connect; sleep; _ } ->
       C.send (connect ()) (C.request "/hour");
       C.send (connect ()) (C.request "/slow");
       sleep 5.;
       raise Enough)
   with
   | exception Enough -> ()
   | () -> Alcotest.fail "it returned");
  check
    (Alcotest.slist Alcotest.string String.compare)
    "both are over"
    [ "GET /hour /hour 200 stopped -"; "GET /slow /slow - stopped -" ]
    (List.map summary (seen ()))

(* -- WebSockets ------------------------------------------------------------- *)

let websockets () =
  let handler ~sleep:_ req =
    Kirin.Websocket.upgrade ~ping_every:30. req (Kirin.Websocket.iter ignore)
  in
  let check_one ?(handler = handler) ?(fields = F.fields) expected act =
    let config, seen = watch () in
    let entries =
      S.entries_of (fun () ->
        S.with_server ~config handler (fun { connect; sleep; _ } ->
          let c = connect () in
          C.send c (F.ask ~target:"/ws" fields);
          sleep 5.;
          act c;
          ignore (C.await_closed c : float)))
    in
    check_seen expected [ expected ] seen;
    check
      Alcotest.(list string)
      (expected ^ ": no other line") []
      (List.map (fun { Logger.message; _ } -> message) entries)
  in
  check_one "GET /ws - 101 whole -" (fun c -> C.send c F.(frame Close (code 1000)));
  check_one "GET /ws - 101 whole the client has left without a Close frame" C.leave;
  (* The server has ended it before, a second ago. *)
  check_one "GET /ws - 101 whole -" C.leave
    ~handler:(fun ~sleep req ->
      Kirin.Websocket.upgrade req (fun socket -> sleep 4.; Kirin.Websocket.close socket));
  check_one "GET /ws - 101 whole the client does not answer" ignore;
  check_one
    ~fields:(F.fields @ [ ("Origin", "https://evil.example") ])
    "GET /ws - 403 whole Pages from this origin may not connect here (origin https://evil.example)"
    ignore;
  (* Every frame of a client has to be masked. *)
  let config, seen = watch () in
  S.with_server ~config handler (fun { connect; _ } ->
    let c = connect () in
    C.send c (F.ask F.fields ^ F.(frame ~masked:false Text "a"));
    ignore (C.await_closed c : float));
  match seen () with
  | [ { refused = Some _; ending = Whole; _ } ] -> ()
  | requests ->
    Alcotest.failf "a frame that is wrong: %s" (String.concat ", " (List.map summary requests))

(* -- The function that is told ---------------------------------------------- *)

let it_fails () =
  let config = { Kirin.default_config with on_finished = (fun _ -> failwith "broken") } in
  let received = ref "" in
  let entries =
    S.entries_of (fun () ->
      received := S.exchange ~config routes (C.request "/item/1" ^ last "/item/2"))
  in
  check
    Alcotest.(list int)
    "the connection goes on" [ 200; 200 ]
    (List.map (fun r -> r.T.status) (T.responses !received));
  let message = "on_finished failed: Failure(\"broken\")" in
  check
    Alcotest.(list (pair string (option string)))
    "the log knows, and which request it was"
    (List.map (fun r -> (message, T.header "x-request-id" r)) (T.responses !received))
    (List.map (fun { Logger.message; request_id; _ } -> (message, request_id)) entries)

(* The function that takes the entries of the log raises what a cancelled fiber raises, and
   nobody has cancelled one. *)
let the_logger_fails () =
  let lost = Logger.lost () in
  let ask connect target =
    let c = connect () in
    C.send c (last target);
    ignore (C.await_closed c : float);
    List.map (fun r -> r.T.status) (T.responses (C.received c))
  in
  Logger.redirect (fun _ -> raise (Eio.Cancel.Cancelled Exit));
  Fun.protect ~finally:(fun () -> Logger.configure ~output:stderr ()) (fun () ->
    S.with_server routes (fun { connect; _ } ->
      check Alcotest.(list int) "a defect" [ 500 ] (ask connect "/raises");
      check Alcotest.(list int) "the server goes on" [ 200 ] (ask connect "/item/1")));
  (* A line for each request, and one for the defect. *)
  check Alcotest.int "what is lost" 3 (Logger.lost () - lost)

(* -- The line --------------------------------------------------------------- *)

(* One of each, to change. *)
let requests () =
  let config, seen = watch () in
  ignore (S.exchange ~config routes (C.request "/item/42?token=secret" ^ "nonsense\r\n\r\n") : string);
  match seen () with
  | [ request; unreadable ] ->
    ( { request with id = "a"; seconds = 0.00321; sent = 512 },
      { unreadable with seconds = 0.00001; sent = 301; client = None } )
  | requests -> Alcotest.failf "%d requests" (List.length requests)

let sentences () =
  let request, unreadable = requests () in
  let check_line expected request = check Alcotest.string expected expected (Finished.to_string request) in
  check_line "GET /item/42 200 3.2ms 512B 127.0.0.1" request;
  check_line "GET /item/42 200 75.0s 512B 127.0.0.1, the client left"
    { request with seconds = 75.04; ending = Client_left };
  check_line "GET /item/42 200 3.2ms 512B 127.0.0.1, cut short" { request with ending = Cut };
  check_line "GET /item/42 200 3.2ms 512B 127.0.0.1, the client did not take it"
    { request with ending = Stalled };
  check_line "GET /item/42 - 3.2ms 0B 127.0.0.1, the server stopped"
    { request with status = None; sent = 0; ending = Stopped };
  check_line "GET /item/42 413 3.2ms 512B 127.0.0.1: too long"
    { request with status = Some `Request_entity_too_large; refused = Some "too long" };
  check_line "a request that could not be read 400 0.0ms 301B: malformed request line" unreadable

let values () =
  let request, unreadable = requests () in
  let check_fields name expected request =
    check Alcotest.string name expected (Yojson.Safe.to_string (`Assoc (Finished.fields request)))
  in
  check_fields "a request"
    {|{"method":"GET","path":"/item/42","protocol":"HTTP/1.1","route":"/item/:id","status":200,"seconds":0.00321,"sent":512,"client":"127.0.0.1","ending":"whole"}|}
    request;
  check_fields "one that could not be read"
    {|{"status":400,"seconds":1e-05,"sent":301,"ending":"whole","refused":"malformed request line"}|}
    unreadable

(* What a client has sent. *)
let long_texts () =
  let long = "/" ^ String.make 5000 'a' in
  let request handler wire =
    let config, seen = watch () in
    ignore (S.exchange ~config handler wire : string);
    List.hd (seen ())
  in
  let path = request routes (last long) in
  let origin =
    request
      (fun ~sleep:_ req -> Kirin.Websocket.upgrade req ignore)
      (F.ask (F.fields @ [ ("Origin", "https:/" ^ long) ]))
  in
  List.iter
    (fun text ->
      check Alcotest.bool (Printf.sprintf "%d bytes" (String.length text)) true
        (String.length text < 700 && T.contains text "/aaaa" && T.contains text "more bytes"))
    [ Finished.to_string path; value "path" path; Finished.to_string origin; value "refused" origin ]

(* What the log has about a request when nobody says something else. *)
let the_log () =
  let received = ref "" in
  let entries_of ?min_level () =
    S.entries_of ?min_level (fun () -> received := S.exchange routes (last "/item/42"))
  in
  (match entries_of () with
   | [ { level = Info; message; context; request_id; source = None; backtrace = None;
         trace_id = None; span_id = None; time = _ } ] ->
     check Alcotest.bool message true (String.starts_with ~prefix:"GET /item/42 200 0.0ms " message);
     check Alcotest.string "the route is a value" {|"/item/:id"|}
       (Yojson.Safe.to_string (List.assoc "route" context));
     check
       Alcotest.(option string)
       "the id"
       (T.header "x-request-id" (List.hd (T.responses !received)))
       request_id
   | entries -> Alcotest.failf "%d entries" (List.length entries));
  check Alcotest.int "the level is Info" 0 (List.length (entries_of ~min_level:Warn ()))

(* The client hears nothing of that. *)
let where_a_handler_has_failed () =
  let handler ~sleep:_ _ = raise Exit in
  match S.entries_of (fun () -> ignore (S.exchange handler (last "/") : string)) with
  | [ { level = Error; message; backtrace = Some backtrace; _ }; { level = Info; _ } ] ->
    check Alcotest.string "why" "Failed: GET /: Stdlib.Exit" message;
    check Alcotest.bool backtrace true (T.contains backtrace "test_finished.ml")
  | entries -> Alcotest.failf "%d entries" (List.length entries)

(* In text the values are in the sentence already. *)
let in_a_line () =
  let request, _ = requests () in
  let check_line format suffix =
    match S.lines_of ~format (fun () -> Logger.finished request) with
    | [ line ] -> check Alcotest.bool line true (String.ends_with ~suffix line)
    | lines -> Alcotest.failf "%d lines" (List.length lines)
  in
  check_line `Text "Z INFO  GET /item/42 200 3.2ms 512B 127.0.0.1 request=a";
  check_line `Json
    {|"level":"INFO","message":"GET /item/42 200 3.2ms 512B 127.0.0.1","context":{"method":"GET","path":"/item/42","protocol":"HTTP/1.1","route":"/item/:id","status":200,"seconds":0.00321,"sent":512,"client":"127.0.0.1","ending":"whole"},"request_id":"a"}|}

let test name fn = Alcotest.test_case name `Quick fn

let () =
  Alcotest.run "finished requests"
    [
      ( "one for each request",
        [
          test "every request" every_request;
          test "one after the other" one_after_the_other;
          test "no request" no_request;
          test "who asks, and how long it takes" who_and_when;
          test "not the whole response" not_the_whole_response;
          test "a server that is cancelled" a_server_that_is_cancelled;
          test "WebSockets" websockets;
          test "a function that fails" it_fails;
          test "a logger that fails" the_logger_fails;
        ] );
      ( "the line",
        [
          test "sentences" sentences;
          test "values" values;
          test "long texts" long_texts;
          test "in the log" the_log;
          test "where a handler has failed" where_a_handler_has_failed;
          test "in text and in JSON" in_a_line;
        ] );
    ]
