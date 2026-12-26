(* Which spans there are, what is in them, and how they get out of the program. What is
   said about a trace between programs is in test_trace_context.ml. *)

module C = Test_client
module F = Test_frames
module Logger = Kirin.Logger
module Response = Kirin.Response
module S = Test_served
module T = Test_responses
module Trace = Kirin.Trace

let check = Alcotest.check

(* A tracer, and all that it has exported. *)
let tracer ?sample () =
  let exported = ref [] in
  (Trace.create ?sample (fun spans -> exported := !exported @ spans), exported)

let config tracer = { Kirin.default_config with on_finished = ignore; tracer = Some tracer }

(* The spans of the requests in [wire], the last of which ends the connection. *)
let spans_of ?sample handler wire =
  let tracer, exported = tracer ?sample () in
  ignore (S.exchange ~config:(config tracer) handler wire : string);
  !exported

let last ?meth ?(headers = []) target = C.request ?meth ~headers:(C.close @ headers) target

let named name spans =
  match List.filter (fun (span : Trace.span) -> span.name = name) spans with
  | [ span ] -> span
  | found -> Alcotest.failf "%d spans have the name %S" (List.length found) name

let seconds (span : Trace.span) = float_of_int (span.ended - span.began) /. 1e9

(* -- Which one is a part of which ------------------------------------------- *)

(* The spans that are a part of [parent], as in "GET[view[query]]", in the order in which
   they began. *)
let tree ?parent spans =
  let rec inside parent =
    List.filter (fun (span : Trace.span) -> span.parent_id = parent) spans
    |> List.stable_sort (fun (a : Trace.span) (b : Trace.span) -> compare a.began b.began)
    |> List.map (fun (span : Trace.span) ->
      match inside (Some span.span_id) with
      | "" -> span.name
      | parts -> Printf.sprintf "%s[%s]" span.name parts)
    |> String.concat " "
  in
  inside parent

let whoever_runs () =
  let handler ~sleep req =
    let work name seconds = Trace.span name (fun () -> sleep seconds) in
    Kirin.Request.background req (fun () -> sleep 8.; work "background" 50.);
    (* It goes on when the handler has returned. *)
    let (_ : unit Eio.Promise.or_exn) =
      Kirin.Request.fork req (fun () -> sleep 2.; work "fork" 6.)
    in
    Trace.span "view" (fun () ->
      sleep 1.;
      work "query" 2.;
      Eio.Fiber.both
        (fun () -> sleep 1.; work "a fiber" 1.)
        (fun () -> sleep 2.; work "another" 1.));
    Response.stream (fun send -> sleep 1.; work "stream" 3.; send "a")
  in
  let spans = spans_of handler (last "/") in
  check Alcotest.string "each one finds its parent"
    "GET[view[query a fiber another] fork stream background]" (tree spans);
  let trace_ids = List.map (fun (span : Trace.span) -> span.trace_id) spans in
  check Alcotest.int "one trace" 1 (List.length (List.sort_uniq compare trace_ids));
  let request = named "GET" spans in
  List.iter
    (fun (name, began, lasts) ->
      let span = named name spans in
      check (Alcotest.float 1e-6) (name ^ ": begins") began
        (float_of_int (span.began - request.began) /. 1e9);
      check (Alcotest.float 1e-6) (name ^ ": lasts") lasts (seconds span))
    [
      ("GET", 0., 10.); ("view", 0., 6.); ("query", 1., 2.); ("a fiber", 4., 1.);
      ("another", 5., 1.); ("fork", 2., 6.); ("stream", 7., 3.); ("background", 8., 50.);
    ]

let each_request () =
  let handler ~sleep:_ _ = Trace.span "view" (fun () -> Kirin.text "ok") in
  let spans = spans_of handler (C.request "/" ^ last ~meth:"POST" "/") in
  check Alcotest.int "two for each" 4 (List.length spans);
  check Alcotest.bool "a trace of its own" true
    ((named "GET" spans).trace_id <> (named "POST" spans).trace_id)

exception Broken of int

let failures () =
  let handler ~sleep _ =
    let raises name fn = match Trace.span name fn with () -> () | exception Broken 7 -> () in
    raises "raises" (fun () -> raise (Broken 7));
    raises "says so, and raises" (fun () -> Trace.set_error "first"; raise (Broken 7));
    Trace.span "says so" (fun () -> Trace.set_error "no such user");
    Trace.span "says much" (fun () -> Trace.set_error (String.make 10_000 'x'));
    Trace.span "outer" (fun () -> Trace.span "inner" (fun () -> Trace.set_error "only this one"));
    Eio.Fiber.first (fun () -> Trace.span "is cancelled" (fun () -> sleep 9.)) (fun () -> sleep 1.);
    Kirin.text "ok"
  in
  let spans = spans_of handler (last "/") in
  let check_error name expected =
    check Alcotest.(option string) name expected (named name spans).error
  in
  let broken = Some (Printexc.to_string (Broken 7)) in
  check_error "raises" broken;
  check_error "says so, and raises" broken;
  check_error "says so" (Some "no such user");
  check_error "outer" None;
  check_error "inner" (Some "only this one");
  check_error "is cancelled" (Some "cancelled");
  check (Alcotest.float 1e-6) "until then" 1. (seconds (named "is cancelled" spans));
  check_error "GET" None;
  let length = Option.fold (named "says much" spans).error ~none:0 ~some:String.length in
  check Alcotest.bool "not all of it" true (length > 0 && length < 600)

let attributes () =
  let handler ~sleep:_ _ =
    Trace.span "view" ~kind:Consumer ~attributes:[ ("a", `Int 1); ("b", `Bool true) ] (fun () ->
      Trace.add [ ("c", `Float 0.5); ("a", `String "later") ]);
    Trace.add [ ("user", `Int 42) ];
    Kirin.text "ok"
  in
  let spans = spans_of handler (last "/") in
  let view = named "view" spans in
  check Alcotest.bool "each name once, with the last value" true
    (view.attributes = [ ("b", `Bool true); ("c", `Float 0.5); ("a", `String "later") ]);
  check Alcotest.bool "its kind" true (view.kind = Trace.Consumer);
  check Alcotest.bool "outside of it, to the request" true
    (List.assoc_opt "user" (named "GET" spans).attributes = Some (`Int 42))

(* -- The span of a request -------------------------------------------------- *)

let shown (span : Trace.span) =
  List.map
    (fun (name, value) ->
      match value with
      | `String text -> name ^ "=" ^ text
      | `Int n -> name ^ "=" ^ string_of_int n
      | `Float _ | `Bool _ -> name ^ "=?")
    span.attributes

let the_request () =
  let routes ~sleep =
    let stream write _ = Response.stream write in
    Kirin.router
      [
        Kirin.get "/item/:id" (fun _ -> Kirin.text "ok");
        Kirin.get "/raises" (fun _ -> failwith "a defect");
        Kirin.get "/says" (fun _ -> Trace.set_error "sold out"; Kirin.text "sorry");
        Kirin.get "/hour" (stream (fun send -> send "a"; sleep 3600.; send "b"));
        Kirin.get "/cut" (stream (fun send -> send "a"; sleep 2.; failwith "a defect"));
        Kirin.get "/ws" (fun req -> Kirin.Websocket.upgrade req (Kirin.Websocket.iter ignore));
      ]
  in
  let the_span ?(meanwhile = ignore) wire =
    let tracer, exported = tracer () in
    S.with_server ~config:(config tracer) routes (fun { connect; sleep; _ } ->
      let c = connect () in
      C.send c wire;
      sleep 5.;
      meanwhile c;
      ignore (C.await_closed c : float));
    match !exported with
    | [ span ] -> span
    | spans -> Alcotest.failf "%s: %d spans" wire (List.length spans)
  in
  let check_one ?meanwhile ?error ?(lasts = 0.) ?(meth = [ "http.request.method=GET" ]) ?route
      ?error_type wire name path status =
    let span = the_span ?meanwhile wire in
    let some name value = List.map (fun value -> name ^ "=" ^ value) (Option.to_list value) in
    check Alcotest.string (wire ^ ": name") name span.name;
    check Alcotest.bool (wire ^ ": kind") true (span.kind = Trace.Server);
    check Alcotest.(option string) (wire ^ ": error") error span.error;
    check (Alcotest.float 1e-6) (wire ^ ": lasts") lasts (seconds span);
    check Alcotest.(list string) (wire ^ ": attributes")
      (List.concat
         [ meth; [ "url.path=" ^ path; "network.protocol.version=1.1" ]; some "http.route" route;
           [ "http.response.status_code=" ^ status; "client.address=127.0.0.1" ];
           some "error.type" error_type ])
      (shown span)
  in
  check_one (last "/item/7?token=secret") "GET /item/:id" "/item/7" "200" ~route:"/item/:id";
  check_one (last "/nowhere") "GET" "/nowhere" "404";
  check_one (last "/raises") "GET /raises" "/raises" "500" ~route:"/raises" ~error:"500"
    ~error_type:"500";
  check_one (last "/says") "GET /says" "/says" "200" ~route:"/says" ~error:"sold out";
  check_one (last "/cut") "GET /cut" "/cut" "200" ~route:"/cut" ~error:"cut" ~error_type:"cut"
    ~lasts:2.;
  (* This is how most event streams end. *)
  check_one (last "/hour") "GET /hour" "/hour" "200" ~route:"/hour" ~error_type:"client_left"
    ~meanwhile:C.leave ~lasts:5.;
  check_one (F.ask ~target:"/ws" F.fields) "GET /ws" "/ws" "101" ~route:"/ws" ~lasts:5.
    ~meanwhile:(fun c -> C.send c F.(frame Close (code 1000)));
  (* A client can make up as many methods as it likes, and paths of any length. *)
  check_one (last ~meth:"BREW" "/item/7") "HTTP" "/item/7" "405"
    ~meth:[ "http.request.method=_OTHER"; "http.request.method_original=BREW" ];
  List.iter
    (fun text -> check Alcotest.bool "nothing is long" true (String.length text < 600))
    (shown (the_span (last ("/" ^ String.make 5000 'x'))))

let nobody_has_seen_it () =
  let handler ~sleep:_ _ = Kirin.text "ok" in
  List.iter
    (fun wire -> check Alcotest.int wire 0 (List.length (spans_of handler wire)))
    [ "nonsense\r\n\r\n"; "GET / HTTP/1.1\r\n" ]

(* -- Who decides which traces are kept -------------------------------------- *)

let trace_id = "4bf92f3577b34da6a3ce929d0e0e4736"
let parent_id = "00f067aa0ba902b7"
let parent flags = ("traceparent", String.concat "-" [ "00"; trace_id; parent_id; flags ])

let whoever_asks () =
  let said = ref [] in
  let handler ~sleep:_ _ =
    for i = 1 to 3 do
      Trace.span (string_of_int i) ~kind:Client (fun () -> said := Trace.headers () :: !said)
    done;
    Kirin.text "ok"
  in
  let ask ~sample flags =
    said := [];
    spans_of ~sample handler (last "/" ~headers:[ parent flags; ("tracestate", "a=1,b=2") ])
  in
  let spans = ask ~sample:0. "01" in
  check Alcotest.string "a part of what asks" "GET[1 2 3]" (tree ~parent:parent_id spans);
  List.iter
    (fun (span : Trace.span) ->
      check Alcotest.string "the same trace" trace_id span.trace_id;
      check Alcotest.(list string) "what others have said" [ "a=1"; "b=2" ] span.state)
    spans;
  let said_by name =
    [ ("traceparent", Printf.sprintf "00-%s-%s-01" trace_id (named name spans).span_id);
      ("tracestate", "a=1,b=2") ]
  in
  check Alcotest.(list (list (pair string string))) "each call is a parent of its own"
    (List.map said_by [ "1"; "2"; "3" ]) (List.rev !said);
  let ids = List.map (fun (span : Trace.span) -> span.span_id) spans in
  check Alcotest.int "four ids" 4 (List.length (List.sort_uniq compare ids));
  check Alcotest.int "what is not kept there is not kept here" 0
    (List.length (ask ~sample:1. "00"));
  check Alcotest.int "but they hear of it" 3 (List.length !said)

(* The rule of OpenTelemetry, so that several programs decide the same. *)
let is_kept ~sample trace_id =
  let random = float_of_string ("0x" ^ String.sub trace_id 18 14) in
  random >= (1. -. sample) *. (2. ** 56.)

let a_part_of_them () =
  let said = ref [] in
  let handler ~sleep:_ _ =
    Trace.span "view" (fun () ->
      match String.split_on_char '-' (List.assoc "traceparent" (Trace.headers ())) with
      | [ _; trace_id; _; flags ] -> said := (trace_id, flags) :: !said; Kirin.text "ok"
      | parts -> failwith (String.concat "-" parts))
  in
  let count = 400 in
  let wire = String.concat "" (List.init (count - 1) (fun _ -> C.request "/")) ^ last "/" in
  let kept sample =
    said := [];
    let spans = spans_of ~sample handler wire in
    let requests = List.filter (fun (span : Trace.span) -> span.name = "GET") spans in
    let kept = List.filter (fun (trace_id, _) -> is_kept ~sample trace_id) (List.rev !said) in
    check Alcotest.int "all were served" count (List.length !said);
    check Alcotest.(list string) "exactly these" (List.map fst kept)
      (List.map (fun (span : Trace.span) -> span.trace_id) requests);
    check Alcotest.int "with all that is in them" (2 * List.length kept) (List.length spans);
    List.iter
      (fun (trace_id, flags) ->
        check Alcotest.string "the next program hears of it"
          (if is_kept ~sample trace_id then "03" else "02")
          flags)
      !said;
    List.length kept
  in
  check Alcotest.int "all" count (kept 1.);
  check Alcotest.int "none" 0 (kept 0.);
  (* Chance goes further than that less than once in a million million times. *)
  let half = kept 0.5 in
  check Alcotest.bool "about a half" true (half > 125 && half < 275);
  List.iter
    (fun sample ->
      match Trace.create ~sample ignore with
      | (_ : Trace.t) -> Alcotest.failf "%g is taken" sample
      | exception Invalid_argument _ -> ())
    [ -0.1; 1.1; nan; infinity ]

(* -- Where there is no trace ------------------------------------------------ *)

let nowhere () =
  let check_nothing where =
    check Alcotest.int where 7 (Trace.span "view" (fun () -> Trace.add [ ("a", `Int 1) ]; 7));
    Trace.set_error "nobody hears it";
    check Alcotest.(list (pair string string)) (where ^ ": no headers") [] (Trace.headers ())
  in
  check_nothing "outside of an event loop";
  Eio_mock.Backend.run (fun () -> check_nothing "outside of a trace");
  let config = { Kirin.default_config with on_finished = ignore } in
  let handler ~sleep:_ _ = check_nothing "in a server without a tracer"; Kirin.text "ok" in
  check Alcotest.(list string) "the response" [ "ok" ]
    (List.map T.body (S.responses ~config handler (last "/" ~headers:[ parent "01" ])))

(* -- In the log ------------------------------------------------------------- *)

let in_the_log () =
  let tracer, exported = tracer () in
  let config = { (config tracer) with on_finished = Logger.finished } in
  let handler ~sleep:_ _ =
    Logger.info "request";
    Trace.span "view" (fun () -> Logger.info "view");
    Kirin.text "ok"
  in
  let ask headers () = ignore (S.exchange ~config handler (last "/" ~headers) : string) in
  let ids = Alcotest.(list (pair (option string) (option string))) in
  let said fn =
    List.map (fun { Logger.trace_id; span_id; _ } -> (trace_id, span_id)) (S.entries_of fn)
  in
  let seen = said (ask [ parent "01" ]) in
  let of_span name = (Some trace_id, Some (named name !exported).span_id) in
  check ids "the lines of a request, and the one about it"
    [ of_span "GET"; of_span "view"; of_span "GET" ] seen;
  let nothing = (None, None) in
  check ids "nobody can look these up" [ nothing; nothing; nothing ] (said (ask [ parent "00" ]));
  check ids "outside of a request" [ nothing ] (said (fun () -> Logger.info "nobody asks"));
  let line format =
    exported := [];
    List.find
      (fun line -> T.contains line "INFO" && T.contains line "view")
      (S.lines_of ~format (ask [ parent "01" ]))
  in
  let text = line `Text in
  check Alcotest.bool text true (String.ends_with ~suffix:(" trace=" ^ trace_id) text);
  let json = line `Json in
  let suffix =
    Printf.sprintf {|"trace_id":"%s","span_id":"%s"}|} trace_id (named "view" !exported).span_id
  in
  check Alcotest.bool json true (String.ends_with ~suffix json)

(* -- Exporting -------------------------------------------------------------- *)

(* Runs [fn] with a function to sleep and one that makes so many spans, and is how long
   that took. *)
let exporting export fn =
  Eio_mock.Backend.run_full @@ fun env ->
  let clock = Eio.Stdenv.clock env and mono_clock = Eio.Stdenv.mono_clock env in
  let now () = Eio.Time.now clock and sleep = Eio.Time.sleep clock in
  let make n = for _ = 1 to n do Trace.span "work" ignore done in
  let start = now () in
  let tracer = Trace.create (export ~now:(fun () -> now () -. start) ~sleep) in
  Trace.exporting tracer ~clock ~mono_clock (fun () -> fn ~sleep ~make);
  now () -. start

let when_they_go () =
  let check_batches name ?(takes = 0.) expected fn =
    let batches = ref [] and is_busy = ref false in
    let export ~now ~sleep spans =
      check Alcotest.bool (name ^ ": one at a time") false !is_busy;
      is_busy := true;
      batches := (now (), List.length spans) :: !batches;
      sleep takes;
      is_busy := false
    in
    ignore (exporting export fn : float);
    check Alcotest.(list (pair (float 0.01) int)) name expected (List.rev !batches)
  in
  check_batches "not one by one" [ (15., 3); (105., 1) ] (fun ~sleep ~make ->
    sleep 10.; make 1; sleep 1.; make 2; sleep 89.; make 1; sleep 100.);
  check_batches "as soon as there are many" [ (1., 512); (6., 88) ] (fun ~sleep ~make ->
    sleep 1.; make 600; sleep 100.);
  check_batches "one after the other" ~takes:20. [ (0., 512); (20., 512); (45., 476) ]
    (fun ~sleep ~make -> make 1500; sleep 100.);
  check_batches "what is left at the end" [ (0., 512); (0., 88) ] (fun ~sleep:_ ~make -> make 600);
  check_batches "nothing" [] (fun ~sleep ~make:_ -> sleep 100.)

let what_is_lost () =
  let check_losses name ?(takes = 0.) ?(export = ignore) ~exported ~lost ~says ?lasts fn =
    let before = Trace.lost () and count = ref 0 and took = ref 0. in
    let export ~now ~sleep spans =
      sleep takes;
      export (now ());
      count := !count + List.length spans
    in
    let entries = S.entries_of (fun () -> took := exporting export fn) in
    check Alcotest.int (name ^ ": exported") exported !count;
    check Alcotest.int (name ^ ": lost") lost (Trace.lost () - before);
    check Alcotest.(list string) (name ^ ": the log") says
      (List.map (fun { Logger.message; _ } -> message) entries);
    Option.iter (fun lasts -> check (Alcotest.float 0.01) (name ^ ": lasts") lasts !took) lasts
  in
  let nobody_until time now = if now < time then failwith "nobody is there" in
  let nobody = {|Spans of traces are lost: the export has failed: Failure("nobody is there")|} in
  check_losses "nobody is there for a while" ~export:(nobody_until 30.) ~exported:15 ~lost:30
    ~says:
      [ nobody; "Spans of traces are exported again. 30 were lost";
        "30 spans of traces were lost in all" ]
    (fun ~sleep ~make ->
      for _ = 1 to 4 do make 10; sleep 10. done;
      make 5; sleep 10.);
  check_losses "nobody ever comes" ~export:(nobody_until infinity) ~exported:0 ~lost:10
    ~says:[ nobody; "10 spans of traces were lost in all" ]
    (fun ~sleep ~make -> make 10; sleep 100.);
  check_losses "it hangs" ~takes:1000. ~exported:0 ~lost:10
    ~says:
      [ "Spans of traces are lost: the export has not ended within 30s";
        "10 spans of traces were lost in all" ]
    (fun ~sleep ~make -> make 10; sleep 100.);
  check_losses "too many" ~takes:10. ~exported:(512 + 2048) ~lost:440
    ~says:
      [ "Spans of traces are lost: more are made than are exported";
        "Spans of traces are exported again. 440 were lost"; "440 spans of traces were lost in all" ]
    (fun ~sleep ~make -> make 512; sleep 1.; make (2048 + 440); sleep 100.);
  check_losses "enough time at the end" ~takes:1.5 ~exported:10 ~lost:0 ~says:[] ~lasts:1.5
    (fun ~sleep:_ ~make -> make 10);
  check_losses "not enough" ~takes:3. ~exported:0 ~lost:10
    ~says:[ "10 spans of traces were lost in all" ] ~lasts:2.
    (fun ~sleep:_ ~make -> make 10)

(* A server and the program around it have the same tracer. The second one waits for its
   turn, and that is not a part of its 30 seconds. *)
let two_exporters () =
  Eio_mock.Backend.run_full @@ fun env ->
  let clock = Eio.Stdenv.clock env and mono_clock = Eio.Stdenv.mono_clock env in
  let before = Trace.lost () and count = ref 0 in
  let tracer =
    Trace.create (fun spans ->
      Eio.Time.sleep clock 20.;
      count := !count + List.length spans)
  in
  Trace.exporting tracer ~clock ~mono_clock (fun () ->
    Trace.exporting tracer ~clock ~mono_clock (fun () ->
      for _ = 1 to 1024 do Trace.span "work" ignore done;
      Eio.Time.sleep clock 100.));
  check Alcotest.int "all are exported" 1024 !count;
  check Alcotest.int "none is lost" 0 (Trace.lost () - before)

let no_request_waits () =
  let wait = ref ignore and is_busy = ref false in
  let tracer = Trace.create (fun _ -> is_busy := true; !wait 20.; is_busy := false) in
  let handler ~sleep _ = wait := sleep; Kirin.text "ok" in
  S.with_server ~config:(config tracer) handler (fun { connect; sleep; now; _ } ->
    let ask () =
      let c = connect () in
      C.send c (last "/");
      ignore (C.await_closed c : float)
    in
    ask ();
    sleep 10.;
    check Alcotest.bool "a span is being exported" true !is_busy;
    let before = now () in
    ask ();
    check (Alcotest.float 0.) "the next one is served at once" before (now ()))

(* Otherwise there would always be one more to export. *)
let not_about_itself () =
  Eio_mock.Backend.run_full @@ fun env ->
  let clock = Eio.Stdenv.clock env and mono_clock = Eio.Stdenv.mono_clock env in
  let outer, exported = tracer () in
  let headers = ref [ ("not", "called") ] in
  let inner =
    Trace.create (fun _ -> Trace.span "the export" (fun () -> headers := Trace.headers ()))
  in
  Trace.exporting outer ~clock ~mono_clock (fun () ->
    Trace.exporting inner ~clock ~mono_clock (fun () -> Trace.span "work" ignore));
  check Alcotest.(list (pair string string)) "it is in no trace" [] !headers;
  check Alcotest.int "and makes none" 0 (List.length !exported)

exception Enough

let a_server_that_is_cancelled () =
  let tracer, exported = tracer () in
  let handler ~sleep _ = Trace.span "view" (fun () -> sleep 20.); Kirin.text "ok" in
  (match
     S.with_server ~config:(config tracer) handler (fun { connect; sleep; _ } ->
       C.send (connect ()) (last "/");
       sleep 4.;
       raise Enough)
   with
   | exception Enough -> ()
   | () -> Alcotest.fail "it returned");
  let error name = (named name !exported).error in
  check Alcotest.string "nothing is missing" "GET[view]" (tree !exported);
  check Alcotest.(option string) "the view" (Some "cancelled") (error "view");
  check Alcotest.(option string) "the request" (Some "stopped") (error "GET")

(* -- Several processes and domains ------------------------------------------ *)

let ids_of spans = List.concat_map (fun (span : Trace.span) -> [ span.trace_id; span.span_id ]) spans

let check_all_different name count ids =
  check Alcotest.int name count (List.length (List.sort_uniq compare ids))

(* The state of the random numbers is copied too. This is the first test, because OCaml does
   not fork when there has been a second domain. *)
let a_forked_process () =
  let some_ids () =
    ids_of (spans_of (fun ~sleep:_ _ -> Kirin.text "ok") (C.request "/" ^ C.request "/" ^ last "/"))
  in
  let before = some_ids () in
  let path = Filename.temp_file "kirin-trace" ".ids" in
  let write () =
    Out_channel.with_open_bin path (fun channel ->
      List.iter (fun id -> output_string channel (id ^ "\n")) (some_ids ()))
  in
  (match Unix.fork () with
   | 0 -> Unix._exit (match write () with () -> 0 | exception _ -> 1)
   | child -> ignore (Unix.waitpid [] child : int * Unix.process_status));
  let of_child = In_channel.with_open_bin path In_channel.input_lines in
  Sys.remove path;
  check_all_different "three times three requests" 18 (List.concat [ before; some_ids (); of_child ])

let several_domains () =
  let each = 500 and domains = 3 in
  let seen = ref [] and is_busy = Atomic.make false in
  let export spans =
    if Atomic.exchange is_busy true then failwith "two at the same time";
    seen := spans @ !seen;
    Atomic.set is_busy false
  in
  let tracer = Trace.create export and lost = Trace.lost () in
  let work () =
    (* They stand still, so there is as much time as it takes. *)
    let clock = Eio_mock.Clock.make () and mono_clock = Eio_mock.Clock.Mono.make () in
    Trace.exporting tracer ~clock ~mono_clock (fun () ->
      for _ = 1 to each do Trace.span "work" ignore done)
  in
  Eio_main.run (fun env ->
    let elsewhere () = Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) work in
    Eio.Fiber.all (List.init domains (fun _ -> elsewhere)));
  check Alcotest.int "none is lost" lost (Trace.lost ());
  check_all_different "every id is another one" (2 * each * domains) (ids_of !seen)

let what_time_it_is () =
  let tracer, exported = tracer () in
  let before = Unix.gettimeofday () in
  Eio_main.run (fun env ->
    Trace.exporting tracer ~clock:(Eio.Stdenv.clock env) ~mono_clock:(Eio.Stdenv.mono_clock env)
      (fun () -> Trace.span "work" ignore));
  let after = Unix.gettimeofday () in
  let { Trace.began; ended; _ } = named "work" !exported in
  let is_now time = before -. 1. < float_of_int time /. 1e9 && float_of_int time /. 1e9 < after +. 1. in
  check Alcotest.bool "nanoseconds since 1970" true (is_now began && is_now ended && began <= ended)

(* Somebody sets the time of the machine back while the span runs. *)
let the_time_goes_back () =
  let tracer, exported = tracer () in
  Eio_mock.Backend.run (fun () ->
    let clock = Eio_mock.Clock.make () and mono_clock = Eio_mock.Clock.Mono.make () in
    Eio_mock.Clock.set_time clock 1000.;
    Trace.exporting tracer ~clock ~mono_clock (fun () ->
      Trace.span "work" (fun () ->
        Eio_mock.Clock.set_time clock 400.;
        Eio_mock.Clock.Mono.set_time mono_clock (Mtime.of_uint64_ns 3_000_000_000L))));
  let { Trace.began; ended; _ } = named "work" !exported in
  check
    Alcotest.(pair int int)
    "from the 1000th second to the 1003rd"
    (1_000_000_000_000, 1_003_000_000_000)
    (began, ended)

(* -- For OpenTelemetry ------------------------------------------------------ *)

let json = Alcotest.testable Yojson.Safe.pp Yojson.Safe.equal

let otlp () =
  let span =
    {
      Trace.trace_id = "5b8efff798038103d269b633813fc60c";
      span_id = "eee19b7ec3c1b174";
      parent_id = Some "eee19b7ec3c1b173";
      state = [ "a=1"; "b=2" ];
      name = "GET /item/:id";
      kind = Server;
      began = 1544712660000000000;
      ended = 1544712661000000000;
      attributes = [ ("http.response.status_code", `Int 500) ];
      error = Some "500";
    }
  in
  let strange =
    {
      span with
      parent_id = None;
      state = [];
      name = "say \"hi\"\n";
      kind = Internal;
      attributes =
        [
          ("text", `String "a\"b\\c\n\x1b"); ("bytes", `String "caf\xe9"); ("yes", `Bool true);
          ("half", `Float 0.5); ("nan", `Float nan); ("much", `Float infinity);
          ("little", `Float neg_infinity); ("least", `Int min_int);
        ];
      error = None;
    }
  in
  let only name value =
    match Yojson.Safe.Util.member name value with
    | `List [ one ] -> one
    | other -> Alcotest.failf "%s: %s" name (Yojson.Safe.to_string other)
  in
  let member = Yojson.Safe.Util.member in
  let written ?(resource = []) spans =
    only "resourceSpans" (Yojson.Safe.from_string (Yojson.Safe.to_string (Trace.otlp ~resource spans)))
  in
  let expect name expected found = check json name (Yojson.Safe.from_string expected) found in
  let all = written [ span; strange ] ~resource:[ ("service.name", `String "shop") ] in
  expect "who has made them"
    {|{"attributes":[{"key":"service.name","value":{"stringValue":"shop"}}]}|}
    (member "resource" all);
  let of_scope = only "scopeSpans" all in
  expect "with what" {|"kirin"|} (member "name" (member "scope" of_scope));
  expect "the spans"
    {|[{"traceId":"5b8efff798038103d269b633813fc60c","spanId":"eee19b7ec3c1b174",
        "traceState":"a=1,b=2","parentSpanId":"eee19b7ec3c1b173","name":"GET /item/:id","kind":2,
        "startTimeUnixNano":"1544712660000000000","endTimeUnixNano":"1544712661000000000",
        "attributes":[{"key":"http.response.status_code","value":{"intValue":"500"}}],
        "status":{"code":2,"message":"500"}},
       {"traceId":"5b8efff798038103d269b633813fc60c","spanId":"eee19b7ec3c1b174",
        "name":"say \"hi\"\n","kind":1,
        "startTimeUnixNano":"1544712660000000000","endTimeUnixNano":"1544712661000000000",
        "attributes":[{"key":"text","value":{"stringValue":"a\"b\\c\n\u001b"}},
                      {"key":"bytes","value":{"stringValue":"caf\ufffd"}},
                      {"key":"yes","value":{"boolValue":true}},
                      {"key":"half","value":{"doubleValue":0.5}},
                      {"key":"nan","value":{"doubleValue":"NaN"}},
                      {"key":"much","value":{"doubleValue":"Infinity"}},
                      {"key":"little","value":{"doubleValue":"-Infinity"}},
                      {"key":"least","value":{"intValue":"-4611686018427387904"}}]}]|}
    (member "spans" of_scope);
  let number_of kind =
    member "kind" (only "spans" (only "scopeSpans" (written [ { span with kind } ])))
  in
  check
    Alcotest.(list json)
    "every kind" [ `Int 1; `Int 2; `Int 3; `Int 4; `Int 5 ]
    (List.map number_of Trace.[ Internal; Server; Client; Producer; Consumer ])

let test name fn = Alcotest.test_case name `Quick fn

let () =
  Alcotest.run "traces"
    [
      ("a forked process", [ test "other ids" a_forked_process ]);
      ( "spans",
        [
          test "whoever runs" whoever_runs;
          test "each request" each_request;
          test "failures" failures;
          test "attributes" attributes;
          test "nowhere" nowhere;
        ] );
      ("a request", [ test "its span" the_request; test "nobody has seen it" nobody_has_seen_it ]);
      ( "which are kept",
        [ test "whoever asks decides" whoever_asks; test "a part of them" a_part_of_them ] );
      ("the log", [ test "in the log" in_the_log ]);
      ( "exporting",
        [
          test "when they go" when_they_go;
          test "what is lost" what_is_lost;
          test "two exporters" two_exporters;
          test "no request waits" no_request_waits;
          test "not about itself" not_about_itself;
          test "a server that is cancelled" a_server_that_is_cancelled;
          test "several domains" several_domains;
          test "what time it is" what_time_it_is;
          test "the time goes back" the_time_goes_back;
          test "for OpenTelemetry" otlp;
        ] );
    ]
