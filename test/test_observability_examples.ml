(** The examples of the chapter "Logs, Metrics and Traces" of API.md, of BREAKING-CHANGES.md
    and of the interfaces of Logger, Metrics and Trace, as they are there, and what they
    do. *)

module C = Test_client
module S = Test_served
module T = Test_responses

let check = Alcotest.check

(* What the examples do not have to explain. *)

type order = { id : int }

module Mail = struct
  let sent = ref []
  let send order = sent := order.id :: !sent
end

module Alarm = struct
  let rung = ref []
  let ring ?request_id message = rung := (request_id, message) :: !rung
end

module My_logger = struct
  let written = ref []
  let write severity message context = written := (severity, message, context) :: !written
end

let severity_of = function Kirin.Logger.Debug -> 7 | Info -> 6 | Warn -> 4 | Error -> 3

module Http_client = struct
  let asked = ref []
  let get url ~headers = asked := (url, headers) :: !asked
end

let find_user id = "user " ^ id
let page user = "<h1>" ^ user ^ "</h1>"
let find_account id = if id = "42" then Ok "an account" else Error `Unknown
let error_to_string `Unknown = "nobody has this number"

(* {1 The log} *)

let configure () = Kirin.Logger.configure ~format:`Json ~min_level:Warn ()
let sign_up () = Kirin.Logger.info "Signed up" ~ctx:[ ("user", `Int 42) ]

(* No line when the load balancer asks whether the server is alive. *)
let on_finished (request : Kirin.Finished.t) =
  if request.route <> Some "/live" then Kirin.Logger.finished request

let redirect () =
  Kirin.Logger.redirect (fun { level; message; context; request_id; _ } ->
    My_logger.write (severity_of level) message context;
    if level = Error then Alarm.ring ?request_id message)

let server_timing ~mono_clock handler req =
  let start = Eio.Time.Mono.now mono_clock in
  let response = handler req in
  let took = Mtime.Span.to_float_ns (Mtime.span start (Eio.Time.Mono.now mono_clock)) in
  Kirin.with_header "server-timing" (Printf.sprintf "app;dur=%.1f" (took /. 1e6)) response

(* {1 Metrics} *)

let metrics = Kirin.Metrics.create ()

type payment = Paid | Refused

let payments =
  Kirin.Metrics.counter_by metrics "app_payments_total" ~help:"Payments."
    [ ("result", function Paid -> "paid" | Refused -> "refused") ]

let pay _req =
  Kirin.Metrics.inc payments Paid;
  Kirin.text "Thank you"

let signups =
  Kirin.Metrics.counter metrics "app_signups_total" ~help:"Accounts that were opened."

type result = Done | Failed

let imports =
  Kirin.Metrics.counter_by metrics "imports_total" ~help:"Imports."
    [ ("result", function Done -> "done" | Failed -> "failed") ]

let count result = Kirin.Metrics.inc imports result
let mails = Queue.create ()

let () =
  Kirin.Metrics.gauge_of metrics "app_queue_length" ~help:"Mails to send."
    (fun () -> float (Queue.length mails))

let build = [ ("version", "1.4.2"); ("commit", "b1946ac") ]
let health = Kirin.Health.create ~build [ ("database", fun () -> Kirin.Health.Healthy) ]
let () = Kirin.Metrics.info metrics "app_build_info" ~help:"What runs here." build

(* {1 Traces} *)

let send_mail order =
  Kirin.Trace.span "send mail" ~attributes:[ ("order.id", `Int order.id) ] (fun () ->
    Mail.send order)

let export ~env spans =
  let json = Kirin.Trace.otlp spans ~resource:[ ("service.name", `String "shop") ] in
  Eio.Flow.copy_string (Yojson.Safe.to_string json ^ "\n") (Eio.Stdenv.stdout env)

let ask_for_the_price item =
  Kirin.Trace.span "GET /prices/:item" ~kind:Client (fun () ->
    Http_client.get ("https://prices.internal/prices/" ^ item) ~headers:(Kirin.Trace.headers ()))

let show_user req =
  let user = Kirin.Trace.span "find user" (fun () -> find_user (Kirin.param "id" req)) in
  Kirin.html (page user)

let find_user id =
  Kirin.Trace.span "find user" (fun () ->
    let found = find_account id in
    Result.iter_error (fun e -> Kirin.Trace.set_error (error_to_string e)) found;
    found)

(* {1 Values for views} *)

let language : string Eio.Fiber.key = Eio.Fiber.create_key ()

(* Deep in a view *)
let greeting () =
  match Eio.Fiber.get language with
  | Some "ko" -> "안녕하세요"
  | Some _ | None -> "Hello"

let language_of req = Option.value (Kirin.query "lang" req) ~default:"en"

(* {1 Servers}

   [start] serves until somebody stops the program, so these are only compiled. *)

let _with_metrics () =
  let routes = [ Kirin.post "/pay" pay; Kirin.get "/metrics" (Kirin.Metrics.handler metrics) ] in
  Kirin.start ~config:{ Kirin.default_config with metrics = Some metrics } @@ Kirin.router routes

let _with_traces routes =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let tracer = Some (Kirin.Trace.create (export ~env)) in
  Kirin.run ~sw ~env ~config:{ Kirin.default_config with tracer } @@ Kirin.router routes

(* {1 What they do} *)

let printed = Buffer.create 1000
let env = object method stdout = Eio.Flow.buffer_sink printed end

let config =
  {
    Kirin.default_config with
    on_finished;
    metrics = Some metrics;
    tracer = Some (Kirin.Trace.create (export ~env));
  }

let routes ~sleep:_ =
  Kirin.provide language language_of
  @@ Kirin.router
       (Kirin.Health.routes health
        @ [
            Kirin.post "/pay" pay;
            Kirin.get "/metrics" (Kirin.Metrics.handler metrics);
            Kirin.get "/users/:id" show_user;
            Kirin.get "/accounts/:id" (fun req ->
              match find_user (Kirin.param "id" req) with
              | Ok account -> Kirin.text account
              | Error `Unknown -> Kirin.not_found ());
            Kirin.get "/order" (fun _ ->
              ask_for_the_price "tea";
              send_mail { id = 7 };
              Kirin.text "ok");
            Kirin.get "/greeting" (fun _ -> Kirin.text (greeting ()));
            Kirin.get "/broken" (fun _ -> failwith "a defect");
          ])

let ask ?meth target =
  match S.responses ~config routes (C.request ?meth ~headers:C.close target) with
  | [ response ] -> response
  | responses -> Alcotest.failf "%s: %d responses" target (List.length responses)

let has text part = check Alcotest.bool (part ^ " in " ^ text) true (T.contains text part)

let the_log () =
  let messages fn = List.map (fun { Kirin.Logger.message; _ } -> message) (S.entries_of fn) in
  check Alcotest.(list string) "what the program says" [ "Signed up" ] (messages sign_up);
  let about target = messages (fun () -> ignore (ask target : T.response)) in
  check Alcotest.int "nothing about this one" 0 (List.length (about "/live"));
  check Alcotest.int "but about the others" 1 (List.length (about "/users/42"));
  redirect ();
  ignore (ask "/broken" : T.response);
  configure ();
  Kirin.Logger.configure ~min_level:Info ~output:stderr ();
  (match !Alarm.rung with
   | [ (Some _, message) ] -> has message "a defect"
   | rung -> Alcotest.failf "the alarm has rung %d times" (List.length rung));
  match List.rev !My_logger.written with
  | [ (3, defect, []); (6, request, _ :: _) ] ->
    has defect "a defect";
    has request "GET /broken 500"
  | written -> Alcotest.failf "the other logger has %d entries" (List.length written)

let the_numbers () =
  Kirin.Metrics.inc signups ();
  Kirin.Metrics.inc payments Refused ~by:0;
  List.iter count [ Done; Failed; Failed ];
  Queue.add "a mail" mails;
  has (T.body (ask ~meth:"POST" "/pay")) "Thank you";
  let text = T.body (ask "/metrics") in
  List.iter
    (fun line -> has text (line ^ "\n"))
    [
      {|app_payments_total{result="paid"} 1|}; {|app_payments_total{result="refused"} 0|};
      "app_signups_total 1"; {|imports_total{result="done"} 1|};
      {|imports_total{result="failed"} 2|}; "app_queue_length 1";
      {|app_build_info{version="1.4.2",commit="b1946ac"} 1|}; "http_server_active_requests 1";
    ];
  has (T.body (ask "/health")) {|"build":{"version":"1.4.2","commit":"b1946ac"}|}

let the_traces () =
  Buffer.clear printed;
  has (T.body (ask "/users/42")) "<h1>user 42</h1>";
  ignore (ask "/order" : T.response);
  check Alcotest.int "nobody" 404 (ask "/accounts/7").status;
  check Alcotest.(list int) "the mail" [ 7 ] !Mail.sent;
  (match !Http_client.asked with
   | [ (url, headers) ] ->
     check Alcotest.string "where" "https://prices.internal/prices/tea" url;
     check Alcotest.(list string) "with what" [ "traceparent" ] (List.map fst headers)
   | asked -> Alcotest.failf "asked %d times" (List.length asked));
  match String.split_on_char '\n' (Buffer.contents printed) with
  | [ of_user; of_order; of_nobody; "" ] ->
    List.iter (has of_user) [ {|"name":"find user"|}; {|"name":"GET /users/:id"|} ];
    List.iter (has of_order)
      [
        {|"name":"GET /prices/:item","kind":3|}; {|"name":"send mail"|};
        {|{"key":"order.id","value":{"intValue":"7"}}|}; {|{"stringValue":"shop"}|};
      ];
    has of_nobody {|"message":"nobody has this number"|}
  | lines -> Alcotest.failf "%d lines" (List.length lines - 1)

let a_view () =
  check Alcotest.string "in Korean" "안녕하세요" (T.body (ask "/greeting?lang=ko"));
  check Alcotest.string "nothing said" "Hello" (T.body (ask "/greeting"))

let the_time () =
  Eio_mock.Backend.run_full @@ fun env ->
  let mono_clock = Eio.Stdenv.mono_clock env in
  let handler _ = Eio.Time.Mono.sleep mono_clock 1.5; Kirin.text "ok" in
  let response = server_timing ~mono_clock handler (Kirin.Request.make `GET "/") in
  check Alcotest.(option string) "in milliseconds" (Some "app;dur=1500.0")
    (Kirin.Response.header "server-timing" response)

let test name fn = Alcotest.test_case name `Quick fn

let () =
  Alcotest.run "examples of logs, metrics and traces"
    [
      ( "examples",
        [
          test "the log" the_log; test "the numbers" the_numbers; test "the traces" the_traces;
          test "a view" a_view; test "the time" the_time;
        ] );
    ]
