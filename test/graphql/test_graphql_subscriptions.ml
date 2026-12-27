(* Subscriptions: server-sent events, on a clock that needs no waiting. *)

open Graphql_support
module C = Test_client
module E = Graphql_events

(* -- the application ----------------------------------------------------------------------- *)

let item =
  let odd = Error (G.error "This number is odd" ~code:"ODD") in
  G.obj "Item"
    ~fields:
      [ G.field "number" ~typ:(G.non_null G.int) ~args:G.Arg.[] ~resolve:(fun _ number -> number);
        G.io_field "half" ~typ:G.int ~args:G.Arg.[] ~resolve:(fun _ number ->
          if number mod 2 = 0 then Ok (Some (number / 2)) else odd) ]

let hello = G.field "hello" ~typ:G.string ~args:G.Arg.[] ~resolve:(fun _ () -> Some "hello")

(* [source from send] is what the subscription does. *)
let schema source =
  G.schema [ hello ] ~mutations:[ hello ]
    ~subscriptions:
      [ G.subscription_field "items" ~typ:item
          ~args:G.Arg.[ arg' "from" ~typ:int ~default:(`Int 1) ]
          ~resolve:(fun _ from send -> source from send) ]

let app source = Kirin.router (G.routes "/graphql" ~context:(fun _ -> ()) (schema source))

(* -- a client that reads events ------------------------------------------------------------ *)

let numbered n = E.next (data (Printf.sprintf {|{"items": {"number": %d}}|} n))

let check_headers name headers =
  let check what expected =
    Alcotest.(check (option string)) (name ^ ", " ^ what) (Some expected)
      (List.assoc_opt what headers)
  in
  check "content-type" "text/event-stream";
  check "vary" "accept"

(* Somebody subscribes, and [fn] is what happens then. [around] is a middleware. *)
let subscribe ?(selection = "items { number }") ?(around = Fun.id) source fn =
  Test_served.with_server (fun ~sleep -> around (app (source ~sleep))) @@ fun server ->
  fn server (E.subscribe server (Printf.sprintf "subscription { %s }" selection))

(* -- what comes ---------------------------------------------------------------------------- *)

let one_after_the_other () =
  subscribe ~selection:"items(from: 2) { number } ... { items(from: 2) { half } }"
    (fun ~sleep from send ->
      sleep 5.;
      send (Some from);
      sleep 5.;
      send (Some (from + 1));
      send None;
      Ok ())
  @@ fun server client ->
  let { E.status; headers; _ } = E.stream_of client in
  Alcotest.(check int) "the head comes at once" 200 status;
  check_headers "the head" headers;
  E.check "and nothing else" [] client;
  server.sleep 6.;
  let first = E.next (data {|{"items": {"number": 2, "half": 1}}|}) in
  E.check "after six seconds" [ first ] client;
  server.sleep 5.;
  let odd = error "This number is odd" ~path:{|["items", "half"]|} ~code:"ODD" in
  E.check "after eleven"
    [ first;
      E.next (partial [ odd ] {|{"items": {"number": 3, "half": null}}|});
      E.next (data {|{"items": null}|});
      E.complete ]
    client;
  E.check_ended "that is all" client

let nothing_happens () =
  subscribe (fun ~sleep _ _ -> sleep 40.; Ok ()) @@ fun server client ->
  server.sleep 35.;
  E.check "a proxy sees that somebody is there" [ E.heartbeat; E.heartbeat ] client

let rec count ~sleep number send =
  send (Some number);
  sleep 10.;
  count ~sleep (number + 1) send

(* All that can be compressed is compressed here, however short it is. To do that with events,
   it would have to wait for the last one. *)
let behind_compress () =
  subscribe count ~around:(Kirin.compress ~min_size:1) @@ fun server client ->
  let { E.headers; _ } = E.stream_of client in
  check_headers "the head" headers;
  Alcotest.(check (option string)) "no coding" None (List.assoc_opt "content-encoding" headers);
  E.check "an event comes when it is sent" [ numbered 1 ] client;
  server.sleep 10.;
  E.check "and so does the next one" [ numbered 1; numbered 2 ] client

(* -- how it ends --------------------------------------------------------------------------- *)

let check_log name expected fn =
  Alcotest.(check (list string)) (name ^ ", the log") expected (messages_of fn)

let the_client_leaves () =
  let running = ref 0 in
  let check_running name expected = Alcotest.(check int) name expected !running in
  let source ~sleep from send =
    incr running;
    Fun.protect ~finally:(fun () -> decr running) (fun () ->
      send (Some from);
      sleep 1000.;
      Ok ())
  in
  check_log "that is no failure" [] (fun () ->
    subscribe source @@ fun server client ->
    check_running "somebody is there" 1;
    C.leave client;
    server.sleep 2.;
    check_running "and nothing is left" 0)

let the_source_fails () =
  let check name source error log =
    check_log name log (fun () ->
      subscribe source @@ fun _ client ->
      E.check name
        [ numbered 1; E.next (Printf.sprintf {|{"errors": [%s]}|} error); E.complete ] client;
      E.check_ended name client)
  in
  let path = {|["items"]|} in
  check "an error"
    (fun ~sleep:_ from send ->
      send (Some from);
      Error (G.error "The room is closed" ~code:"CLOSED"))
    (error "The room is closed" ~path ~code:"CLOSED")
    [];
  check "an exception"
    (fun ~sleep:_ from send ->
      send (Some from);
      failwith "a secret")
    (internal path)
    [ {|GraphQL: Subscription.items failed: Failure("a secret")|} ]

(* A client that has got [complete] does not come back. *)
let the_server_stops () =
  subscribe count @@ fun server client ->
  server.sleep 10.;
  server.stop ();
  server.sleep 0.1;
  E.check "the client asks the next server" [ numbered 1; numbered 2 ] client;
  E.check_ended "and does not have to wait" client

(* The client has taken a part of an event when the server stops. *)
let in_the_middle () =
  subscribe count @@ fun server client ->
  C.take_only client 20;
  server.sleep 10.;
  server.stop ();
  server.sleep 1.;
  C.take_only client max_int;
  server.sleep 1.;
  E.check "the event arrives whole" [ numbered 1; numbered 2 ] client;
  E.check_ended "and is the last one" client

(* Nobody takes anything for a minute. That is no fault of the resolver, whatever it makes of
   the exception. *)
let nobody_takes_it () =
  let source ~sleep from send =
    sleep 1.;
    (try while true do send (Some from) done with _ -> ());
    failwith "nobody is there"
  in
  check_log "a client that hangs" [] (fun () ->
    subscribe source @@ fun server client ->
    C.take_only client 0;
    server.sleep 100.;
    Alcotest.(check bool) "the client sees that something is missing" false
      (E.stream_of client).has_ended)

(* -- other requests of such a client ------------------------------------------------------- *)

let runs = ref 0

let ask =
  app (fun from send ->
    incr runs;
    send (Some from);
    Ok ())

let get ?(app = ask) ?(accept = "text/event-stream") document =
  let target = "/graphql?query=" ^ encode document in
  app (Kirin.Request.make `GET target ~headers:[ ("Accept", accept) ])

let post body =
  ask
    (Kirin.Request.make `POST "/graphql" ~body
       ~headers:[ ("Accept", "text/event-stream"); ("Content-Type", "application/json") ])

let check_whole name expected response =
  Alcotest.(check int) (name ^ ", status") 200 (Kirin.Response.status_code response);
  check_headers name (Http.Header.to_list (Kirin.Response.headers response));
  let text = Eio_mock.Backend.run (fun () -> Kirin.Response.body_to_string response) in
  E.check_list name expected (E.read text)

let one_answer () =
  let answer = [ E.next (data {|{"hello": "hello"}|}); E.complete ] in
  check_whole "a query" answer (get "{ hello }");
  check_whole "a mutation" answer (post {|{"query": "mutation { hello }"}|});
  check_whole "not of this schema"
    [ E.next (invalid "Query has no field you"); E.complete ]
    (get "{ you }");
  check_whole "no document"
    [ E.next (refusal "GRAPHQL_PARSE_FAILED" "Line 1 col 2: Syntax error"); E.complete ]
    (post {|{"query": "{"}|});
  let check_refused name status response =
    Alcotest.(check int) name status (Kirin.Response.status_code response)
  in
  check_refused "no JSON" 400 (post "{");
  check_refused "no request" 422 (post "{}");
  check_refused "a mutation by GET" 405 (get "mutation { hello }")

let subscription = "subscription { items { number } }"

let only_as_events () =
  List.iter
    (fun accept -> check_whole accept [ numbered 1; E.complete ] (get subscription ~accept))
    [ "*/*"; "text/*"; "application/graphql-response+json, text/event-stream;q=0.1" ];
  runs := 0;
  let why =
    "The answers to a subscription come as text/event-stream, and Accept does not have it"
  in
  List.iter
    (fun accept ->
      let response = get subscription ~accept in
      Alcotest.(check int) accept 406 (Kirin.Response.status_code response);
      Alcotest.(check string) accept
        (compact (refusal "BAD_REQUEST" why))
        (Kirin.Response.body_to_string response))
    [ "application/json"; "application/json, text/event-stream;q=0" ];
  check_answer (schema (fun _ _ -> incr runs; Ok ())) "without HTTP" subscription
    (refusal "BAD_REQUEST" "A subscription has many answers, and here is room for only one");
  Alcotest.(check int) "nothing ran" 0 !runs

(* As in the answers without events. *)
let no_elements () =
  let app = app (fun _ _ -> Error (G.error "<b> & </b>")) in
  let why = {|"\u003cb\u003e \u0026 \u003c/b\u003e"|} in
  let answer = Printf.sprintf {|{"errors":[{"message":%s,"path":["items"]}]}|} why in
  check_whole "escapes" [ ("next", answer); E.complete ] (get subscription ~app)

let only_one_field () =
  let schema = schema (fun _ _ -> Ok ()) in
  List.iter
    (fun (selection, why) ->
      let document = "subscription { " ^ selection ^ " }" in
      check_answer schema document document (invalid why))
    [ ( "items { number } other: items { number }", "A subscription has to be for one field" );
      ( "items { number } ... { __typename }", "A subscription has to be for one field" );
      ("__typename", "A subscription cannot be only for __typename");
      ( "items @skip(if: false) { number }",
        "@skip cannot stand at the field of a subscription" );
      ( "... @include(if: true) { items { number } }",
        "@include cannot stand at the field of a subscription" );
      ("hello", "Subscription has no field hello") ]

let () =
  Alcotest.run "GraphQL, subscriptions"
    [ ( "events",
        [ case "one after the other" one_after_the_other; case "nothing happens" nothing_happens;
          case "behind compress" behind_compress ] );
      ( "the end",
        [ case "the client leaves" the_client_leaves;
          case "the source fails" the_source_fails;
          case "the server stops" the_server_stops;
          case "in the middle of an event" in_the_middle;
          case "nobody takes it" nobody_takes_it ] );
      ( "requests",
        [ case "one answer" one_answer;
          case "only as events" only_as_events;
          case "no elements" no_elements;
          case "only one field" only_one_field ] ) ]
