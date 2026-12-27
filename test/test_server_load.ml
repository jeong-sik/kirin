(* A server that has too much to do: what its clients hear of that, and what the one who
   runs it. How the limits work is tested in test/http. *)

module C = Test_client
module Client = Kirin_client
module Metrics = Kirin.Metrics
module S = Test_served
module T = Test_responses

let check = Alcotest.check
let page = String.make 100_000 'x'

let routes ~sleep =
  Kirin.router
    [
      Kirin.get "/" (fun _ -> Kirin.text "ok");
      Kirin.get "/page" (fun _ -> Kirin.text page);
      Kirin.get "/slow" (fun _ -> sleep 10.; Kirin.text "done");
    ]

let check_number metrics ?labels name expected =
  check Alcotest.(option (float 0.)) name (Some expected) (S.number ?labels metrics name)

let check_refusals metrics ~requests ~unsent =
  List.iter
    (fun (reason, expected) ->
      check_number metrics "kirin_requests_refused_total" expected ~labels:[ ("reason", reason) ])
    [ ("requests", requests); ("unsent", unsent) ]

let last target = C.request ~headers:C.close target

(* The only response that [c] gets. *)
let response c =
  ignore (C.await_closed c : float);
  match T.responses (C.received c) with
  | [ response ] -> response
  | responses -> Alcotest.failf "%d responses" (List.length responses)

let config metrics =
  { Kirin.default_config with
    max_requests = 2;
    max_unsent = String.length page;
    metrics = Some metrics }

let too_many_requests () =
  let metrics = Metrics.create () in
  let finished = ref [] in
  let on_finished (request : Kirin.Finished.t) = finished := request :: !finished in
  let log =
    S.entries_of (fun () ->
      S.with_server ~config:{ (config metrics) with on_finished } routes
        (fun { connect; sleep; _ } ->
          check_refusals metrics ~requests:0. ~unsent:0.;
          check_number metrics "kirin_requests_limit" 2.;
          for _ = 1 to 2 do C.send (connect ()) (C.request "/slow") done;
          sleep 1.;
          let c = connect () in
          C.send c (last "/");
          let refused = response c in
          check Alcotest.int "the status" 503 refused.status;
          check Alcotest.(option string) "when to come again" (Some "5")
            (T.header "retry-after" refused);
          check Alcotest.string "what the client is told"
            {|{"title":"Service Unavailable","status":503,"detail":"The server has too much to do at the moment. Try again in a few seconds."}|}
            (T.body refused);
          check_refusals metrics ~requests:1. ~unsent:0.;
          sleep 10.;
          let c = connect () in
          C.send c (last "/");
          check Alcotest.int "when the others are done" 200 (response c).status))
  in
  let why =
    List.rev_map
      (fun { Kirin.Finished.status; refused; _ } ->
        (Option.map Http.Status.to_int status, refused))
      !finished
  in
  check
    Alcotest.(list (pair (option int) (option string)))
    "what is known of each request"
    [
      (Some 503, Some "more than 2 requests at the same time"); (Some 200, None); (Some 200, None);
      (Some 200, None);
    ]
    why;
  check Alcotest.(list string) "nothing is wrong with the program" []
    (List.map (fun { Kirin.Logger.message; _ } -> message) log)

let too_much_waits () =
  let metrics = Metrics.create () in
  let length = float (String.length page) in
  let config = { (config metrics) with on_finished = ignore } in
  S.with_server ~config routes (fun { connect; sleep; _ } ->
    let check_waiting ~responses ~bytes =
      check_number metrics "kirin_unsent_responses" responses;
      check_number metrics "kirin_unsent_response_bytes" bytes
    in
    check_number metrics "kirin_unsent_response_limit_bytes" length;
    check_waiting ~responses:0. ~bytes:0.;
    let greedy = connect () in
    C.take_only greedy 0;
    C.send greedy (C.request "/page");
    sleep 1.;
    check_waiting ~responses:1. ~bytes:length;
    let ask () =
      let c = connect () in
      C.send c (last "/");
      (response c).status
    in
    check Alcotest.int "there is no room" 503 (ask ());
    check_refusals metrics ~requests:0. ~unsent:1.;
    ignore (C.await_closed greedy : float);
    check_waiting ~responses:0. ~bytes:0.;
    check Alcotest.int "who took nothing is gone" 200 (ask ()));
  List.iter
    (fun name -> check_number metrics name 0.)
    [ "kirin_requests_limit"; "kirin_unsent_response_limit_bytes"; "kirin_unsent_response_bytes" ]

(* Of a file on the disk only the next part is in the memory. *)
let a_file_on_its_way () =
  let metrics = Metrics.create () in
  let config = { Kirin.default_config with metrics = Some metrics; on_finished = ignore } in
  let path = Filename.temp_file "kirin" ".bin" in
  Fun.protect ~finally:(fun () -> Sys.remove path) @@ fun () ->
  Out_channel.with_open_bin path (fun channel ->
    Out_channel.output_string channel (String.make 500_000 'x'));
  S.with_server ~config (fun ~sleep:_ -> Kirin.file path) (fun { connect; sleep; _ } ->
    let greedy = connect () in
    C.take_only greedy 0;
    C.send greedy (C.request "/");
    sleep 1.;
    check_number metrics "kirin_unsent_responses" 1.;
    check_number metrics "kirin_unsent_response_bytes" 65_536.)

let two_servers () =
  let metrics = Metrics.create () in
  let config = { (config metrics) with on_finished = ignore } in
  let with_a_greedy_client fn =
    S.with_server ~config routes (fun { connect; sleep; _ } ->
      let greedy = connect () in
      C.take_only greedy 0;
      C.send greedy (C.request "/page");
      sleep 0.5;
      fn ())
  in
  let length = float (String.length page) in
  let check_all times =
    check_number metrics "kirin_requests_limit" (times *. 2.);
    check_number metrics "kirin_unsent_response_limit_bytes" (times *. length);
    check_number metrics "kirin_unsent_response_bytes" (times *. length)
  in
  with_a_greedy_client (fun () ->
    check_all 1.;
    with_a_greedy_client (fun () -> check_all 2.);
    check_all 1.);
  check_all 0.

(* -- Real connections ---------------------------------------------------------- *)

(* [fn] gets a client, and what starts a server. The result of that is the address. All of
   them stop when [fn] has returned. *)
let with_servers fn =
  Eio_main.run @@ fun env ->
  Eio.Time.with_timeout_exn env#clock 30. @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  let stop, set_stop = Eio.Promise.create () in
  let start config handler =
    let address, set_address = Eio.Promise.create () in
    let config = { config with Kirin.Server.port = 0; on_finished = ignore } in
    Eio.Fiber.fork ~sw (fun () ->
      Kirin.run ~config ~stop ~on_ready:(Eio.Promise.resolve set_address) ~sw ~env handler);
    match Eio.Promise.await address with
    | `Tcp (_, port) -> Fmt.str "http://127.0.0.1:%d" port
    | `Unix _ -> failwith "this is no port"
  in
  fn ~sw ~start (Client.create ~sw ~env ());
  Eio.Promise.resolve set_stop ()

(* They go to whatever domain is free. The handlers go on when all others have been refused.
   With a number for each domain more of them would run, and nobody would ever tell them
   to. *)
let several_domains () =
  let clients = 50 and at_once = 5 in
  with_servers @@ fun ~sw:_ ~start client ->
  let go_on, set_go_on = Eio.Promise.create () in
  let url =
    start { Kirin.default_config with domains = 3; max_requests = at_once } (fun _ ->
      Eio.Promise.await go_on;
      Kirin.text "ok")
  in
  let refused = ref 0 in
  let ask () =
    match Client.get client url with
    | Ok { status = `OK; _ } -> ()
    | Ok { status = `Service_unavailable; _ } ->
      incr refused;
      if !refused = clients - at_once then Eio.Promise.resolve set_go_on ()
    | Ok { status; _ } -> Alcotest.failf "status %d" (Http.Status.to_int status)
    | Error error -> Alcotest.fail (Client.Error.to_string error)
  in
  Eio.Fiber.all (List.init clients (fun _ -> ask));
  check Alcotest.bool "the first ones were served" true (!refused < clients)

(* The recipe of docs/API.md. A program that has too much to do is alive all the same. *)
let probes_on_a_port_of_their_own () =
  with_servers @@ fun ~sw ~start client ->
  let metrics = Metrics.create () and health = Kirin.Health.create [] in
  let has_begun, set_has_begun = Eio.Promise.create () in
  let go_on, set_go_on = Eio.Promise.create () in
  let slow _ =
    Eio.Promise.resolve set_has_begun ();
    Eio.Promise.await go_on;
    Kirin.text "ok"
  in
  let app =
    start { Kirin.default_config with max_requests = 1; metrics = Some metrics }
      (Kirin.router (Kirin.get "/slow" slow :: Kirin.Health.routes health))
  in
  let probes =
    start Kirin.default_config
      (Kirin.router (Kirin.get "/metrics" (Metrics.handler metrics) :: Kirin.Health.routes health))
  in
  let status url =
    match Client.get client url with
    | Ok { status; _ } -> Http.Status.to_int status
    | Error error -> Alcotest.fail (Client.Error.to_string error)
  in
  let slow = Eio.Fiber.fork_promise ~sw (fun () -> status (app ^ "/slow")) in
  Eio.Promise.await has_begun;
  check Alcotest.int "the server has no room" 503 (status (app ^ "/live"));
  check Alcotest.int "but it is alive" 200 (status (probes ^ "/live"));
  check Alcotest.int "and can be asked how it is" 200 (status (probes ^ "/metrics"));
  check_refusals metrics ~requests:1. ~unsent:0.;
  Eio.Promise.resolve set_go_on ();
  check Alcotest.int "the request is finished" 200 (Eio.Promise.await_exn slow)

let () =
  let case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "server load"
    [
      ( "what is told",
        [ case "too many requests" too_many_requests; case "too much waits" too_much_waits;
          case "a file on its way" a_file_on_its_way; case "two servers" two_servers ] );
      ( "real clients",
        [ case "several domains" several_domains;
          case "probes on a port of their own" probes_on_a_port_of_their_own ] );
    ]
