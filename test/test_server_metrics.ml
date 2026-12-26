(* What a server counts about itself. *)

module C = Test_client
module F = Test_frames
module Limits = Kirin.Limits
module M = Kirin.Metrics
module Request = Kirin.Request
module Response = Kirin.Response
module S = Test_served

let check = Alcotest.check
let number = Alcotest.float 0.

let config ?(limits = Limits.default) ?(max_connections = 100) metrics =
  { Kirin.default_config with limits; max_connections; on_finished = ignore; metrics = Some metrics }

let check_number name expected ?labels metrics metric =
  check (Alcotest.option number) (name ^ ": " ^ metric) (Some expected) (S.number ?labels metrics metric)

(* -- Requests --------------------------------------------------------------- *)

let durations = "http_server_request_duration_seconds"

let requests () =
  let stream write = fun _ -> Response.stream write in
  let routes ~sleep =
    Kirin.router
      [
        Kirin.get "/item/:id" (fun _ -> Kirin.text "ok");
        Kirin.get "/raises" (fun _ -> failwith "a defect");
        Kirin.get "/hour" (stream (fun send -> send "a"; sleep 3600.; send "b"));
        Kirin.get "/cut" (stream (fun send -> send "a"; sleep 2.; failwith "a defect"));
        Kirin.get "/ws" (fun req -> Kirin.Websocket.upgrade req (Kirin.Websocket.iter ignore));
      ]
  in
  let check_one ?(meth = "GET") ?(route = "") ?(status = "200") ?(error = "") ?(meanwhile = ignore)
      ?(within = 0.) wire seconds =
    let metrics = M.create () in
    S.with_server ~config:(config metrics) routes (fun { connect; sleep; _ } ->
      let c = connect () in
      C.send c wire;
      sleep 5.;
      meanwhile c;
      ignore (C.await_closed c : float));
    let labels =
      [ ("http_request_method", meth); ("http_route", route); ("http_response_status_code", status);
        ("error_type", error) ]
    in
    match List.find (fun (family : M.family) -> family.name = durations) (M.read metrics) with
    | { series = [ (seen, Distribution { sum; count = 1; _ }) ]; _ } ->
      check Alcotest.(list (pair string string)) wire labels seen;
      check (Alcotest.float within) (wire ^ ": seconds") seconds sum
    | { series; _ } -> Alcotest.failf "%s: %d series" wire (List.length series)
  in
  let last ?meth target = C.request ?meth ~headers:C.close target in
  check_one (last "/item/7?token=secret") ~route:"/item/:id" 0.;
  check_one (last "/item/7/secret") ~status:"404" 0.;
  check_one (last "/raises") ~route:"/raises" ~status:"500" ~error:"500" 0.;
  check_one (last "/hour") ~route:"/hour" 3600.;
  check_one (last "/cut") ~route:"/cut" ~error:"cut" 2.;
  check_one (last "/hour") ~route:"/hour" ~error:"client_left" ~meanwhile:C.leave 5.;
  check_one (F.ask ~target:"/ws" F.fields) ~route:"/ws" ~status:"101" 5.
    ~meanwhile:(fun c -> C.send c F.(frame Close (code 1000)));
  (* A client can make up as many methods as it likes. *)
  check_one (last ~meth:"BREW" "/item/7") ~meth:"_OTHER" ~status:"405" 0.;
  check_one (last ~meth:"QUERY" "/item/7") ~meth:"QUERY" ~status:"405" 0.;
  check_one "nonsense\r\n\r\n" ~meth:"_OTHER" ~status:"400" 0.;
  (* A limit may end a bit late. *)
  check_one "GET / HTTP/1.1\r\n" ~meth:"_OTHER" ~status:"408" Limits.default.head ~within:1.

(* -- What is open ----------------------------------------------------------- *)

let what_is_open () =
  let metrics = M.create () in
  let see name ?(accepted = 1.) ?(connections = 1.) ?(requests = 0.) ?(upgraded = 0.) ?(events = 0.)
      ?(background = 0.) () =
    List.iter
      (fun (metric, expected) -> check_number name expected metrics metric)
      [
        ("kirin_connections_total", accepted); ("kirin_active_connections", connections);
        ("http_server_active_requests", requests); ("kirin_upgraded_connections", upgraded);
        ("kirin_event_streams", events); ("kirin_background_tasks", background);
      ]
  in
  let routes ~sleep =
    Kirin.router
      [
        Kirin.get "/slow" (fun _ -> sleep 5.; Kirin.text "ok");
        Kirin.get "/stream" (fun _ -> Response.stream (fun send -> send "a"; sleep 5.));
        Kirin.get "/events" (fun _ ->
          Kirin.Sse.stream (fun send -> send (Kirin.Sse.data "a"); sleep 5.));
        Kirin.get "/later" (fun req -> Request.background req (fun () -> sleep 5.); Kirin.text "ok");
        Kirin.get "/ws" (fun req -> Kirin.Websocket.upgrade req (Kirin.Websocket.iter ignore));
      ]
  in
  S.with_server ~config:(config metrics) routes (fun { connect; sleep; _ } ->
    see "nobody is there" ~accepted:0. ~connections:0. ();
    let c = connect () in
    sleep 1.;
    see "nothing is asked for yet" ();
    let ask name wire see_it =
      C.send c wire;
      sleep 1.;
      see_it ();
      sleep 5.;
      see (name ^ " is over") ()
    in
    ask "a request" (C.request "/slow") (see "a request" ~requests:1.);
    ask "a stream" (C.request "/stream") (see "a stream" ~requests:1.);
    ask "an event stream" (C.request "/events") (see "an event stream" ~requests:1. ~events:1.);
    ask "work" (C.request "/later") (see "work in the background" ~background:1.);
    C.send c (F.ask ~target:"/ws" F.fields);
    sleep 1.;
    see "a WebSocket" ~requests:1. ~upgraded:1. ();
    C.send c F.(frame Close (code 1000));
    ignore (C.await_closed c : float);
    sleep 1.;
    see "nobody is left" ~connections:0. ())

exception Enough

let a_server_that_is_cancelled () =
  let metrics = M.create () in
  let gauges =
    [ "kirin_active_connections"; "http_server_active_requests"; "kirin_event_streams";
      "kirin_background_tasks"; "kirin_connections_limit" ]
  in
  let handler ~sleep req =
    Request.background req (fun () -> sleep 100.);
    Kirin.Sse.stream (fun send -> send (Kirin.Sse.data "a"); sleep 100.)
  in
  (match
     S.with_server ~config:(config metrics ~max_connections:1) handler (fun { connect; sleep; _ } ->
       C.send (connect ()) (C.request "/");
       sleep 5.;
       List.iter (check_number "it runs" 1. metrics) gauges;
       raise Enough)
   with
   | exception Enough -> ()
   | () -> Alcotest.fail "it returned");
  List.iter (check_number "it is gone" 0. metrics) gauges

let the_limit () =
  let metrics = M.create () in
  let config = config metrics ~max_connections:2 in
  S.with_server ~config (fun ~sleep:_ _ -> Kirin.text "ok") (fun { connect; sleep; _ } ->
    let see name ~accepted ~reached =
      sleep 1.;
      check_number name 2. metrics "kirin_connections_limit";
      check_number name accepted metrics "kirin_connections_total";
      check_number name reached metrics "kirin_connections_limit_reached_total"
    in
    let first = connect () in
    see "one" ~accepted:1. ~reached:0.;
    let _second = connect () in
    let _third = connect () in
    see "the third one has to wait" ~accepted:2. ~reached:1.;
    C.leave first;
    see "until one has left" ~accepted:3. ~reached:1.);
  check_number "after the server" 0. metrics "kirin_connections_limit"

let what_was_not_accepted () =
  let metrics = M.create () in
  let see name ~no_resources ~connection_lost =
    List.iter
      (fun (error, expected) ->
        check_number (name ^ ", " ^ error) expected metrics "kirin_accept_errors_total"
          ~labels:[ ("error_type", error) ])
      [ ("no_resources", no_resources); ("connection_lost", connection_lost) ]
  in
  S.with_server ~config:(config metrics) (fun ~sleep:_ _ -> Kirin.text "ok") (fun { fail; sleep; _ } ->
    see "from the beginning" ~no_resources:0. ~connection_lost:0.;
    fail (Unix.Unix_error (EMFILE, "accept", ""));
    fail (Unix.Unix_error (ECONNABORTED, "accept", ""));
    fail (Unix.Unix_error (ENFILE, "accept", ""));
    sleep 10.;
    see "after three" ~no_resources:2. ~connection_lost:1.);
  check_number "nobody was there" 0. metrics "kirin_connections_total"

(* -- The process ------------------------------------------------------------ *)

let several_servers () =
  let metrics = M.create () in
  let config = config metrics ~max_connections:3 in
  let served fn = S.with_server ~config (fun ~sleep:_ _ -> Kirin.text "ok") fn in
  let ask { S.connect; _ } =
    let c = connect () in
    C.send c (C.request ~headers:C.close "/");
    ignore (C.await_closed c : float)
  in
  served ask;
  served (fun outer ->
    ask outer;
    served (fun inner ->
      ask inner;
      check_number "two at the same time" 6. metrics "kirin_connections_limit"));
  check_number "all of them" 3. metrics "kirin_connections_total"

(* Another program looks at this one, when all is open that it needs itself. *)
let check_descriptors now =
  let input, output =
    Unix.open_process_args "/bin/sh"
      [| "sh"; "-c"; "read go; ls /proc/$0/fd"; string_of_int (Unix.getpid ()) |]
  in
  output_string output "go\n";
  flush output;
  let descriptors = List.length (In_channel.input_lines input) in
  check number "as many as ls sees" (float descriptors) (now ());
  ignore (Unix.close_process (input, output) : Unix.process_status)

let the_process () =
  let before_it = Unix.gettimeofday () in
  let metrics = M.create () in
  S.with_server ~config:(config metrics) (fun ~sleep:_ _ -> Kirin.text "ok") @@ fun _ ->
  let now name =
    match S.number metrics name with
    | Some x -> x
    | None -> Alcotest.failf "there is no %s" name
  in
  let check_true name is_true = check Alcotest.bool name true is_true in
  (* A worker of a cluster begins later than its master, which has loaded the program. *)
  let start = now "process_start_time_seconds" in
  check_true (Printf.sprintf "%f: when it began to serve" start)
    (before_it <= start && start <= Unix.gettimeofday ());
  let grows name fn =
    let before = now name in
    fn ();
    check_true (Printf.sprintf "%s: more than %g" name before) (now name > before)
  in
  grows "process_cpu_seconds_total" (fun () ->
    let enough = Sys.time () +. 0.01 in
    while Sys.time () < enough do ignore (Sys.opaque_identity (ref 0)) done);
  grows "ocaml_gc_minor_collections_total" Gc.minor;
  grows "ocaml_gc_major_collections_total" Gc.full_major;
  let before = now "process_open_fds" in
  In_channel.with_open_bin Sys.executable_name (fun _ ->
    check number "one more descriptor" (before +. 1.) (now "process_open_fds"));
  if Sys.file_exists "/proc/self/fd" then check_descriptors (fun () -> now "process_open_fds");
  check_true "a heap" (now "ocaml_gc_heap_bytes" > 100_000.);
  check number "no line of the log is lost" (float (Kirin.Logger.lost ())) (now "kirin_log_lines_lost_total");
  let memory = S.number metrics "process_resident_memory_bytes" in
  if Sys.file_exists "/proc/self/status" then
    check_true "the memory" (Option.get memory > 1_000_000.)
  else check (Alcotest.option number) "nobody can tell the memory" None memory

let lost_spans () =
  let metrics = M.create () in
  let tracer = Some (Kirin.Trace.create (fun _ -> failwith "nobody is there")) in
  let config = { (config metrics) with tracer } in
  S.with_server ~config (fun ~sleep:_ _ -> Kirin.text "ok") (fun { connect; sleep; _ } ->
    let name = "kirin_spans_lost_total" in
    let before = Option.get (S.number metrics name) in
    C.send (connect ()) (C.request "/" ^ C.request "/");
    sleep 10.;
    check_number "one for each request" (before +. 2.) metrics name)

let test name fn = Alcotest.test_case name `Quick fn

let () =
  Alcotest.run "metrics of a server"
    [
      ("requests", [ test "requests" requests ]);
      ( "connections",
        [
          test "what is open" what_is_open;
          test "a server that is cancelled" a_server_that_is_cancelled;
          test "the limit" the_limit;
          test "what was not accepted" what_was_not_accepted;
        ] );
      ( "the process",
        [
          test "several servers" several_servers;
          test "the process" the_process;
          test "lost spans" lost_spans;
        ] );
    ]
