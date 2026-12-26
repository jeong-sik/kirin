(* MCP over connections, on a clock that needs no waiting: how answers arrive,
   and what becomes of a call when its client leaves or takes it back. *)

module M = Mcp_messages
module C = Test_client
module T = Test_responses
module S = Test_served
module Mcp = Kirin_mcp
module Schema = Kirin.Schema

(* -- both ends -------------------------------------------------------------- *)

let serve_to access ?on_finished features =
  Kirin.router (Mcp.routes (Mcp.server ~name:"test" ~version:"1" features) ?on_finished ~access)

let serve ?on_finished features = serve_to Mcp.anyone ?on_finished features

(* [fn connect] with the server that [serve ~sleep] makes, once. *)
let with_clients ?limits serve fn =
  let server = ref None in
  let respond ~sw:_ ~sleep request =
    let handler =
      match !server with
      | Some handler -> handler
      | None ->
        let handler = serve ~sleep in
        server := Some handler;
        handler
    in
    Kirin.Response.to_http (Kirin.Server.answer handler (Kirin.Request.of_connection request))
  in
  C.with_clients ?limits respond fn

let post headers body = C.request ~meth:"POST" ~headers ~body "/mcp"

(* A request of 2026-07-28. *)
let ask ?(id = `Int 1) ?token ?(headers = []) meth params =
  post (M.headers meth params @ headers) (M.message ~id meth (params @ [ M.meta ?token () ]))

let call ?id ?token ?headers name arguments = ask ?id ?token ?headers "tools/call" (M.call name arguments)

let send connect wire =
  let c : C.t = connect () in
  C.send c wire;
  c.sleep 0.01;
  c

let response (c : C.t) = T.only_response (C.received c)
let status c = (response c).status

(* All that has come so far, also of a stream that goes on. *)
let events c = M.events (C.received c)
let has_ended c = match T.parse_responses (C.received c) with Ok [ _ ] -> true | Ok _ | Error _ -> false
let text_of json = match M.at "result.content.0.text" json with `String text -> text | _ -> "nothing"
let answer c = text_of (Yojson.Safe.from_string (T.body (response c)))
let content_type c = T.header "content-type" (response c)

let start connect =
  let c = send connect (post [ M.content_type ] (M.initialize ())) in
  match T.header "mcp-session-id" (response c) with
  | Some session -> session
  | None -> Alcotest.failf "no session: %s" (C.received c)

let in_session session body = post (M.session_headers session) body

let call_in session ?(id = `Int 1) name arguments =
  in_session session (M.message ~id "tools/call" (M.call name arguments))

(* Takes so many seconds, and says what has become of that. *)
let wait ~sleep ended =
  Mcp.tool "wait" ~description:"" Schema.(field "seconds" (float ())) (fun _ seconds ->
    match sleep seconds with
    | () -> ended := Some "done"; Ok [ Mcp.text "done" ]
    | exception (Eio.Cancel.Cancelled _ as exn) -> ended := Some "cancelled"; raise exn)

let seconds n = [ ("seconds", `Float n) ]
let check_ended name expected ended = Alcotest.(check (option string)) name expected !ended

(* Whatever a limit is, it ends a bit later. *)
let check_time name expected at =
  if at < expected || at > expected +. 1.1 then Alcotest.failf "%s: at %g, not at %g" name at expected

let time_of text (c : C.t) =
  match List.find_opt (fun (_, bytes) -> T.contains bytes text) (List.rev c.writes) with
  | Some (at, _) -> at
  | None -> Alcotest.failf "no %S in %S" text (C.received c)

(* -- how answers arrive ----------------------------------------------------- *)

(* A tool may take longer than the handlers of the same application. *)
let as_json () =
  let ended = ref None in
  let limits = { Kirin.Limits.default with handler = 5. } in
  with_clients ~limits (fun ~sleep -> serve [ wait ~sleep ended ]) @@ fun connect ->
  let c = send connect (call "wait" (seconds 10.)) in
  c.sleep 9.;
  Alcotest.(check string) "nothing before it is there" "" (C.received c);
  c.sleep 1.;
  Alcotest.(check string) "the result" "done" (answer c);
  Alcotest.(check bool) "as JSON" true (String.starts_with ~prefix:"application/json" (Option.get (content_type c)));
  Alcotest.(check bool) "the connection can be used again" false (C.is_closed c)

(* So whoever writes an audit has written it before the client knows more. *)
let after_whoever_listens () =
  let ended = ref None in
  let heard = ref None in
  let serve ~sleep =
    let on_finished (call : unit Mcp.finished) = sleep 5.; heard := call.name in
    serve ~on_finished [ wait ~sleep ended ]
  in
  with_clients serve @@ fun connect ->
  let c = send connect (call "wait" (seconds 2.)) in
  c.sleep 6.;
  check_ended "the call is over" (Some "done") ended;
  Alcotest.(check string) "but not for the client" "" (C.received c);
  c.sleep 2.;
  Alcotest.(check (option string)) "whoever listens knows it" (Some "wait") !heard;
  Alcotest.(check string) "then the client" "done" (answer c)

let as_a_stream () =
  let ended = ref None in
  with_clients (fun ~sleep -> serve [ wait ~sleep ended ]) @@ fun connect ->
  let c = send connect (call "wait" (seconds 100.)) in
  c.sleep 99.;
  check_time "after a while the client knows that there will be an answer" 15. (time_of "HTTP/1.1 200" c);
  Alcotest.(check bool) "and that somebody works on it" true (T.contains (C.received c) ":\n\n");
  Alcotest.(check int) "no message" 0 (List.length (events c));
  c.sleep 2.;
  Alcotest.(check (list string)) "the answer" [ "done" ] (List.map text_of (events c));
  Alcotest.(check bool) "ends the stream" true (has_ended c);
  Alcotest.(check (option string)) "of events" (Some "text/event-stream") (content_type c);
  Alcotest.(check (option string)) "that proxies pass on at once" (Some "no")
    (T.header "x-accel-buffering" (response c));
  C.leave c;
  ignore (C.await_closed c : float);
  Alcotest.(check (list string)) "nothing went wrong" [] (c.failures @ c.troubles)

let reports () =
  let tool ~sleep =
    Mcp.tool "work" ~description:"" (Schema.return ()) (fun call () ->
      List.iter
        (fun values -> sleep 1.; List.iter (Mcp.progress call ~total:10.) values)
        [ [ 1. ]; [ 1. ]; [ 0.5 ]; [ 3. ]; [ 10.; 5. ] ];
      sleep 1.;
      Error "it has failed")
  in
  with_clients (fun ~sleep -> serve [ tool ~sleep ]) @@ fun connect ->
  let c = send connect (call ~token:(`Int 7) "work" []) in
  c.sleep 1.5;
  let progress json = M.at "params.progress" json in
  Alcotest.(check (list M.json)) "the first one comes at once" [ `Float 1. ] (List.map progress (events c));
  c.sleep 5.;
  (match List.rev (events c) with
   | answer :: reports ->
     Alcotest.(check (list M.json)) "every one is more than the last" [ `Float 1.; `Float 3.; `Float 10. ]
       (List.rev_map progress reports);
     M.check_json "a tool can still fail" {|"it has failed"|} (M.at "result.content.0.text" answer);
     M.check_json "as an error" "true" (M.at "result.isError" answer)
   | [] -> Alcotest.fail "no events");
  Alcotest.(check bool) "the end" true (has_ended c)

(* After 15 seconds the answer becomes a stream. A report from that moment belongs to
   it, whether the tool wakes up before the limit or after it. *)
let a_report_in_that_moment () =
  let tool ~sleep =
    Mcp.tool "work" ~description:"" Schema.(field "sleep" (list (float ()))) (fun call times ->
      List.iter sleep times;
      Mcp.progress call 1.;
      sleep 5.;
      Ok [ Mcp.text "done" ])
  in
  with_clients (fun ~sleep -> serve [ tool ~sleep ]) @@ fun connect ->
  let start times =
    let c = connect () in
    let times = List.map (fun seconds -> `Float seconds) times in
    C.send c (call ~token:(`Int 7) "work" [ ("sleep", `List times) ]);
    (Yojson.Safe.to_string (`List times), c)
  in
  (* Nobody has promised when exactly it is, so this tries every eighth of a second. *)
  let around i =
    let seconds = 14. +. (float_of_int i /. 8.) in
    [ start [ seconds ]; start [ seconds -. 0.125; 0.125 ] ]
  in
  let clients = List.concat (List.init 24 around) in
  let clock : C.t = connect () in
  clock.sleep 30.;
  List.iter
    (fun (name, c) ->
      match events c with
      | [ report; answer ] ->
        M.check_json (name ^ ": the report") "1.0" (M.at "params.progress" report);
        Alcotest.(check string) (name ^ ": the answer") "done" (text_of answer)
      | events -> Alcotest.failf "%s: %d events" name (List.length events))
    clients

(* The tool does not wait for a client that does not read. *)
let a_slow_client () =
  let ended = ref None in
  let tool ~sleep =
    Mcp.tool "work" ~description:"" (Schema.return ()) (fun call () ->
      for i = 1 to 1000 do sleep 0.01; Mcp.progress call (float_of_int i) done;
      ended := Some "done";
      Ok [ Mcp.text "done" ])
  in
  with_clients (fun ~sleep -> serve [ tool ~sleep ]) @@ fun connect ->
  let c = connect () in
  C.take_only c 1000;
  C.send c (call ~token:(`Int 7) "work" []);
  c.sleep 20.;
  check_ended "the work is done" (Some "done") ended;
  Alcotest.(check bool) "the client has not got all of it" false (has_ended c);
  C.take c max_int;
  c.sleep 1.;
  match List.rev (events c) with
  | answer :: last :: before ->
    Alcotest.(check string) "the answer" "done" (text_of answer);
    M.check_json "the last report" "1000.0" (M.at "params.progress" last);
    Alcotest.(check bool) "and not all the others" true (List.length before < 20)
  | _ -> Alcotest.fail "no events"

(* -- the end of a call ------------------------------------------------------ *)

(* Some code makes an exception of its own out of every other one. *)
let wrapped ~sleep ended =
  Mcp.tool "wrapped" ~description:"" Schema.(field "seconds" (float ())) (fun _ seconds ->
    match sleep seconds with
    | () -> ended := Some "done"; Ok [ Mcp.text "done" ]
    | exception exn -> ended := Some "cancelled"; failwith ("the work has failed: " ^ Printexc.to_string exn))

(* The log has nothing about it, and whoever listens hears of it to the end. *)
let the_client_leaves () =
  let log = ref "" in
  let check name after =
    let ended = ref None in
    let heard = ref [] in
    let serve ~sleep =
      let on_finished (call : unit Mcp.finished) =
        sleep 1.;
        heard := (call.name, call.outcome = Mcp.Cancelled) :: !heard
      in
      serve ~on_finished [ wait ~sleep ended; wrapped ~sleep ended ]
    in
    with_clients serve @@ fun connect ->
    let c = send connect (call name (seconds 1000.)) in
    c.sleep after;
    check_ended "it runs" None ended;
    C.leave c;
    c.sleep 0.1;
    check_ended "it was cancelled" (Some "cancelled") ended;
    c.sleep 2.;
    Alcotest.(check (list (pair (option string) bool))) "whoever listens" [ (Some name, true) ] !heard
  in
  let path = Filename.temp_file "kirin-mcp-log" ".txt" in
  Fun.protect ~finally:(fun () -> Sys.remove path) (fun () ->
    Out_channel.with_open_bin path (fun output ->
      Kirin.Logger.configure ~format:`Text ~output ();
      Fun.protect
        ~finally:(fun () -> Kirin.Logger.configure ~format:`Json ~output:stderr ())
        (fun () ->
          check "wait" 3.;
          check "wait" 20.;
          check "wrapped" 3.;
          check "wrapped" 20.));
    log := In_channel.with_open_bin path In_channel.input_all);
  Alcotest.(check bool) ("that is no failure of the tool: " ^ !log) false (T.contains !log "failed")

(* The functions that the application is asked before a call need not notice that
   nobody waits any more. *)
let the_client_leaves_before_the_call () =
  let runs = ref 0 in
  let heard = ref [] in
  let on_finished (call : unit Mcp.finished) = heard := (call.asked, call.outcome = Mcp.Cancelled) :: !heard in
  let tool = Mcp.tool "tool" ~description:"" (Schema.return ()) (fun _ () -> incr runs; Ok []) in
  let server = Mcp.server ~name:"test" ~version:"1" [ tool ] in
  let check name request routes =
    heard := [];
    let serve ~sleep =
      let slowly value = Eio.Cancel.protect (fun () -> sleep 5.); value in
      Kirin.router (routes ~slowly)
    in
    with_clients serve @@ fun connect ->
    let c = send connect request in
    c.sleep 2.;
    C.leave c;
    c.sleep 5.;
    Alcotest.(check int) (name ^ ": the tool does not run") 0 !runs;
    Alcotest.(check (list (pair string bool))) (name ^ ": whoever listens") [ ("tool", true) ] !heard
  in
  check "the server" (call "tool" []) (fun ~slowly ->
    Mcp.routes (Mcp.server_for (fun () -> slowly server)) ~on_finished ~access:Mcp.anyone);
  check "the id of the caller" (call_in "one" "tool" []) (fun ~slowly ->
    let access = Mcp.access ~id:(fun () -> slowly "") (fun _ -> Ok ()) in
    Mcp.routes server ~on_finished ~access)

let taken_back () =
  let ended = ref None in
  with_clients (fun ~sleep -> serve [ wait ~sleep ended ]) @@ fun connect ->
  let session = start connect in
  let other = start connect in
  let cancel session id = status (send connect (in_session session (M.cancelled id))) in
  let check after =
    ended := None;
    let c = send connect (call_in session ~id:(`Int 5) "wait" (seconds 100.)) in
    c.sleep after;
    Alcotest.(check int) "somebody else has a call with this id, too" 202 (cancel other (`Int 5));
    Alcotest.(check int) "there is none with this one" 202 (cancel session (`String "5"));
    c.sleep 0.1;
    check_ended "it still runs" None ended;
    Alcotest.(check int) "the client takes it back" 202 (cancel session (`Int 5));
    c.sleep 0.1;
    check_ended "it was cancelled" (Some "cancelled") ended;
    Alcotest.(check bool) "the response ends" true (has_ended c);
    Alcotest.(check (option string)) "as a stream" (Some "text/event-stream") (content_type c);
    Alcotest.(check int) "without an answer" 0 (List.length (events c))
  in
  (* Before the answer has become an event stream, and after that. *)
  check 1.;
  check 20.;
  ended := None;
  let c = send connect (call_in session ~id:(`Int 5) "wait" (seconds 1.)) in
  c.sleep 1.;
  Alcotest.(check string) "the next one with this id is another call" "done" (answer c)

(* Only the one who has started a call can take it back, in the same session. *)
let whose_call () =
  let ended = ref None in
  let name req = Option.to_result (Kirin.Request.header "authorization" req) ~none:Mcp.Unauthenticated in
  with_clients (fun ~sleep -> serve_to (Mcp.access ~id:Fun.id name) [ wait ~sleep ended ]) @@ fun connect ->
  let post who session message =
    let session = Option.fold session ~none:[] ~some:(fun session -> [ ("Mcp-Session-Id", session) ]) in
    let headers = [ M.content_type; ("MCP-Protocol-Version", M.legacy); ("Authorization", who) ] in
    send connect (post (headers @ session) message)
  in
  let start who session =
    ended := None;
    post who session (M.message ~id:(`Int 5) "tools/call" (M.call "wait" (seconds 10.)))
  in
  let cancel who session = Alcotest.(check int) "it is heard" 202 (status (post who session (M.cancelled (`Int 5)))) in
  let c = start "ada" (Some "one") in
  cancel "bob" (Some "one");
  cancel "ada" (Some "two");
  cancel "ada" None;
  c.sleep 0.1;
  check_ended "the call of ada goes on" None ended;
  cancel "ada" (Some "one");
  c.sleep 0.1;
  check_ended "until ada takes it back" (Some "cancelled") ended;
  let c = start "ada" None in
  cancel "ada" None;
  cancel "ada" (Some "one");
  c.sleep 11.;
  check_ended "a call without a session goes on to its end" (Some "done") ended;
  Alcotest.(check string) "with an answer" "done" (answer c)

(* The client says that it goes. It is not gone before it closes the connection. *)
let the_session_ends () =
  let ended = ref None in
  with_clients (fun ~sleep -> serve [ wait ~sleep ended ]) @@ fun connect ->
  let session = start connect in
  let c = send connect (call_in session "wait" (seconds 100.)) in
  let delete = C.request ~meth:"DELETE" ~headers:[ ("Mcp-Session-Id", session) ] "/mcp" in
  Alcotest.(check int) "nothing is kept that could end" 405 (status (send connect delete));
  c.sleep 2.;
  check_ended "the call goes on" None ended;
  C.leave c;
  c.sleep 0.1;
  check_ended "until then" (Some "cancelled") ended

(* As the server does it: what is running has some time to end, and what is left then
   is cancelled. *)
let the_server_stops () =
  let ended = ref None in
  let heard = ref [] in
  let serve ~sleep =
    let on_finished (call : unit Mcp.finished) = heard := (call.outcome = Mcp.Cancelled) :: !heard in
    serve ~on_finished [ wait ~sleep ended ]
  in
  with_clients serve @@ fun connect ->
  let start n = send connect (call "wait" (seconds n)) in
  let streaming = start 100. in
  streaming.sleep 16.;
  Alcotest.(check bool) "its answer has begun" true (T.contains (C.received streaming) "HTTP/1.1 200");
  let long = start 100. in
  let short = start 5. in
  short.finish ();
  short.sleep 6.;
  Alcotest.(check string) "there is time for this one" "done" (answer short);
  Alcotest.(check (list bool)) "and it is not the end of the others" [ false ] !heard;
  short.cancel ();
  short.sleep 0.1;
  check_ended "then they are cancelled" (Some "cancelled") ended;
  Alcotest.(check (list bool)) "whoever listens" [ true; true; false ] !heard;
  List.iter
    (fun c -> Alcotest.(check bool) "the end of the connection" true (C.is_closed c))
    [ long; streaming ];
  Alcotest.(check string) "without an answer" "" (C.received long);
  Alcotest.(check int) "in the stream neither" 0 (List.length (events streaming));
  Alcotest.(check bool) "which does not look whole" false (has_ended streaming)

(* A tool can be told that something else was cancelled. That is a failure. *)
let another_cancellation () =
  let tool =
    Mcp.tool "tool" ~description:"" (Schema.return ()) (fun _ () -> raise (Eio.Cancel.Cancelled Exit))
  in
  with_clients (fun ~sleep:_ -> serve [ tool ]) @@ fun connect ->
  Alcotest.(check string) "the client gets an answer" "The tool failed because of an internal error."
    (answer (send connect (call "tool" [])))

(* -- several clients -------------------------------------------------------- *)

(* They use the same ids and tokens at the same time. *)
let two_clients () =
  let tool ~sleep =
    Mcp.tool "count" ~description:"" Schema.(field "from" (int ())) (fun call from ->
      for i = from to from + 2 do Mcp.progress call (float_of_int i); sleep 1. done;
      Ok [ Mcp.text (string_of_int from) ])
  in
  with_clients (fun ~sleep -> serve [ tool ~sleep ]) @@ fun connect ->
  let ask from = send connect (call ~token:(`Int 1) "count" [ ("from", `Int from) ]) in
  let one = ask 10 in
  let other = ask 20 in
  one.sleep 5.;
  let check c from =
    Alcotest.(check (list M.json)) "its own reports, and its own answer"
      [ `Float (from +. 0.); `Float (from +. 1.); `Float (from +. 2.); `Null ]
      (List.map (M.at "params.progress") (events c));
    Alcotest.(check string) "its own answer" (Printf.sprintf "%.0f" from) (text_of (List.nth (events c) 3))
  in
  check one 10.;
  check other 20.

(* A call, and the message that takes it back, may come in on two domains. *)
let on_several_domains () =
  let session = M.session_headers "one" in
  let post handler body = handler (Kirin.Request.make `POST "/mcp" ~headers:session ~body) in
  let start handler id = post handler (M.message ~id "tools/call" (M.call "wait" [])) in
  let has_no_answer response = M.events (Kirin.Response.body_to_string response) = [] in
  let wait began =
    Mcp.tool "wait" ~description:"" (Schema.return ()) (fun _ () -> began (); Eio.Fiber.await_cancel ())
  in
  Eio_main.run @@ fun env ->
  let on_another_domain fn = Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) fn in
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 60. @@ fun () ->
  let handler = serve [ wait ignore ] in
  let calls number =
    on_another_domain (fun () ->
      List.for_all
        (fun i ->
          let id = `Int ((number * 1000) + i) in
          let response, _ = Eio.Fiber.pair (fun () -> start handler id) (fun () -> post handler (M.cancelled id)) in
          has_no_answer response)
        (List.init 1000 Fun.id))
  in
  Alcotest.(check (list bool)) "nobody loses a call" [ true; true; true; true ]
    (Eio.Fiber.List.map calls [ 0; 1; 2; 3 ]);
  let has_begun, begin_ = Eio.Promise.create () in
  let handler = serve [ wait (fun () -> Eio.Promise.resolve begin_ ()) ] in
  let cancelled, () =
    Eio.Fiber.pair
      (fun () -> on_another_domain (fun () -> has_no_answer (start handler (`Int 1))))
      (fun () ->
        Eio.Promise.await has_begun;
        Alcotest.(check int) "it is heard" 202 (Kirin.Response.status_code (post handler (M.cancelled (`Int 1)))))
  in
  Alcotest.(check bool) "from one domain to another" true cancelled

(* A tool may use other domains, and report from there. *)
let reports_from_other_domains () =
  let tool =
    Mcp.tool "work" ~description:"" (Schema.return ()) (fun call () ->
      let report from =
        Domain.spawn (fun () ->
          for i = 0 to 999 do Mcp.progress call (float_of_int ((4 * i) + from)) done)
      in
      List.iter Domain.join (List.init 4 report);
      Ok [ Mcp.text "done" ])
  in
  let wire = call ~token:(`Int 1) ~headers:C.close "work" [] in
  let response = T.only_response (Test_socket.exchange (serve [ tool ]) wire) in
  match M.events (T.body response) with
  | [ report; answer ] ->
    M.check_json "the highest one" "3999.0" (M.at "params.progress" report);
    Alcotest.(check string) "the answer" "done" (text_of answer)
  | events -> Alcotest.failf "%d events" (List.length events)

(* Looks again and again, so that two domains can meet. With fewer processors than
   domains, the other one may not be running: then it takes its time. *)
let wait_for counter i =
  let rec look times =
    if Atomic.get counter < i then
      if times = 0 then begin Unix.sleepf 0.0001; look 1000 end
      else begin Domain.cpu_relax (); look (times - 1) end
  in
  look 1000

(* In each round the tool reports an odd number, and another domain the next one, at
   the same moment. The tool holds its domain until both are done, so the client can
   only get what is left at the end of a round. *)
let reports_at_the_same_moment () =
  let rounds = 2000 in
  let tool =
    Mcp.tool "work" ~description:"" (Schema.return ()) (fun call () ->
      let round = Atomic.make 0 and answered = Atomic.make 0 in
      let other =
        Domain.spawn (fun () ->
          for i = 1 to rounds do
            wait_for round i;
            Mcp.progress call (float_of_int (2 * i));
            Atomic.set answered i
          done)
      in
      Fun.protect ~finally:(fun () -> Atomic.set round rounds; Domain.join other) (fun () ->
        for i = 1 to rounds do
          Atomic.set round i;
          (* The other domain needs a moment to see that. Nobody knows how long, so this
             one tries every delay, up to about half a microsecond. *)
          for step = 1 to i mod 500 do ignore (Sys.opaque_identity step : int) done;
          Mcp.progress call (float_of_int ((2 * i) - 1));
          wait_for answered i;
          (* The report goes out before the next round. *)
          for _ = 1 to 3 do Eio.Fiber.yield () done
        done);
      Ok [ Mcp.text "done" ])
  in
  let wire = call ~token:(`Int 1) ~headers:C.close "work" [] in
  let response = T.only_response (Test_socket.exchange (serve [ tool ]) wire) in
  let reported event = match M.at "params.progress" event with `Float value -> Some value | _ -> None in
  let reports = List.filter_map reported (M.events (T.body response)) in
  Alcotest.(check bool) "there are reports" true (reports <> []);
  Alcotest.(check (list (float 0.))) "none is the lower one of the two" []
    (List.filter (fun value -> Float.rem value 2. <> 0.) reports)

(* -- limits ----------------------------------------------------------------- *)

(* Who may not call is told so, whether the body comes or not. *)
let before_the_body () =
  let down = Kirin.problem `Service_unavailable |> Kirin.with_header "Retry-After" "30" in
  let principal req =
    let has_token = Option.is_some (Kirin.Request.header "authorization" req) in
    Error (if has_token then Mcp.Answer down else Mcp.Unauthenticated)
  in
  with_clients (fun ~sleep:_ -> serve_to (Mcp.access ~id:Fun.id principal) []) @@ fun connect ->
  let refused fields =
    let head = "POST /mcp HTTP/1.1\r\nHost: t\r\nContent-Type: application/json\r\nContent-Length: 1000\r\n" in
    let c = send connect (head ^ fields ^ "\r\n") in
    (* So long the server waits for the rest of a body that nobody has read. *)
    c.sleep (Kirin.Limits.default.close +. 1.1);
    response c
  in
  Alcotest.(check int) "refused" 401 (refused "").status;
  let told = refused "Authorization: Bearer ada\r\n" in
  Alcotest.(check int) "not now" 503 told.status;
  List.iter
    (fun (field, expected) -> Alcotest.(check (option string)) field (Some expected) (T.header field told))
    [ ("retry-after", "30"); ("content-type", "application/problem+json") ]

let a_long_body () =
  let runs = ref 0 in
  let tool = Mcp.tool "tool" ~description:"" (Schema.return ()) (fun _ () -> incr runs; Ok []) in
  let limits = { Kirin.Limits.default with body_size = 1000 } in
  with_clients ~limits (fun ~sleep:_ -> serve [ tool ]) @@ fun connect ->
  Alcotest.(check int) "as long as it may be" 200 (status (send connect (call "tool" [])));
  let page = "http://localhost:3000" in
  let long = call "tool" ~headers:[ ("Origin", page) ] [ ("text", `String (String.make 1000 'x')) ] in
  let refused = send connect long in
  Alcotest.(check int) "too long" 413 (status refused);
  Alcotest.(check (option string)) "a web page can read that" (Some page)
    (T.header "access-control-allow-origin" (response refused));
  Alcotest.(check int) "the tool has run once" 1 !runs

(* -- the log ---------------------------------------------------------------- *)

(* What a tool says belongs to the request that has called it, also when the handler
   has returned long ago, because the answer has become a stream. *)
let in_the_log () =
  let says ~sleep =
    Mcp.tool "says" ~description:"" (Schema.return ()) (fun _ () ->
      Kirin.Logger.info "it begins";
      sleep 20.;
      Kirin.Logger.info "it ends";
      Ok [])
  in
  let entries =
    S.entries_of ~min_level:Info (fun () ->
      S.with_server
        (fun ~sleep -> serve [ says ~sleep ])
        (fun { connect; _ } ->
          let c = send connect (call "says" []) in
          c.sleep 30.;
          Alcotest.(check (option string)) "a stream" (Some "text/event-stream") (content_type c)))
  in
  let id_of beginning =
    let is_it (entry : Kirin.Logger.entry) = String.starts_with ~prefix:beginning entry.message in
    match List.filter is_it entries with
    | [ { request_id = Some id; _ } ] -> id
    | found -> Alcotest.failf "%S: %d lines, or no id" beginning (List.length found)
  in
  let id = id_of "POST /mcp" in
  Alcotest.(check (list string)) "the lines of the tool" [ id; id ] [ id_of "it begins"; id_of "it ends" ]

let () =
  let case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "mcp over http"
    [ ( "answers",
        [ case "as JSON" as_json; case "after whoever listens" after_whoever_listens;
          case "as an event stream" as_a_stream; case "reports" reports;
          case "a report in that moment" a_report_in_that_moment; case "a slow client" a_slow_client ] );
      ( "the end of a call",
        [ case "the client leaves" the_client_leaves;
          case "the client leaves before the call" the_client_leaves_before_the_call;
          case "the client takes it back" taken_back;
          case "whose call it is" whose_call; case "the session ends" the_session_ends;
          case "the server stops" the_server_stops;
          case "another cancellation" another_cancellation ] );
      ( "several clients",
        [ case "two at a time" two_clients; case "on several domains" on_several_domains;
          case "reports from other domains" reports_from_other_domains;
          case "reports at the same moment" reports_at_the_same_moment ] );
      ("limits", [ case "before the body" before_the_body; case "a long body" a_long_body ]);
      ("the log", [ case "the lines of a tool" in_the_log ]) ]
