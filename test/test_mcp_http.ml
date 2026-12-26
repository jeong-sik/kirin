(* MCP over connections, on a clock that needs no waiting: how answers arrive,
   and what becomes of a call when its client leaves or takes it back. *)

module M = Mcp_messages
module C = Test_client
module T = Test_responses
module Mcp = Kirin_mcp
module Schema = Kirin.Schema

(* -- both ends -------------------------------------------------------------- *)

let serve_to access features =
  Kirin.router (Mcp.routes (Mcp.server ~name:"test" ~version:"1" features) ~access)

let serve features = serve_to Mcp.anyone features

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
    handler (Kirin.Request.of_connection request)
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
        (fun value -> sleep 1.; Mcp.progress call value ~total:4.)
        [ 1.; 1.; 0.5; 3.; 4. ];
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
     Alcotest.(check (list M.json)) "every one is more than the last" [ `Float 1.; `Float 3.; `Float 4. ]
       (List.rev_map progress reports);
     M.check_json "a tool can still fail" {|"it has failed"|} (M.at "result.content.0.text" answer);
     M.check_json "as an error" "true" (M.at "result.isError" answer)
   | [] -> Alcotest.fail "no events");
  Alcotest.(check bool) "the end" true (has_ended c)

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
  | answer :: newest :: before ->
    Alcotest.(check string) "the answer" "done" (text_of answer);
    M.check_json "the newest report" "1000.0" (M.at "params.progress" newest);
    Alcotest.(check bool) "and not all the others" true (List.length before < 20)
  | _ -> Alcotest.fail "no events"

(* -- the end of a call ------------------------------------------------------ *)

let the_client_leaves () =
  let log = ref "" in
  let check after =
    let ended = ref None in
    with_clients (fun ~sleep -> serve [ wait ~sleep ended ]) @@ fun connect ->
    let c = send connect (call "wait" (seconds 1000.)) in
    c.sleep after;
    check_ended "it runs" None ended;
    C.leave c;
    c.sleep 0.1;
    check_ended "it was cancelled" (Some "cancelled") ended
  in
  let path = Filename.temp_file "kirin-mcp-log" ".txt" in
  Fun.protect ~finally:(fun () -> Sys.remove path) (fun () ->
    Out_channel.with_open_bin path (fun output ->
      Kirin.Logger.configure ~format:`Text ~output ();
      Fun.protect
        ~finally:(fun () -> Kirin.Logger.configure ~format:`Json ~output:stderr ())
        (fun () ->
          check 3.;
          check 20.));
    log := In_channel.with_open_bin path In_channel.input_all);
  Alcotest.(check bool) ("that is no failure of the tool: " ^ !log) false (T.contains !log "failed")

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

let the_session_ends () =
  let ended = ref None in
  with_clients (fun ~sleep -> serve [ wait ~sleep ended ]) @@ fun connect ->
  let session = start connect in
  let c = send connect (call_in session "wait" (seconds 20.)) in
  let delete = C.request ~meth:"DELETE" ~headers:[ ("Mcp-Session-Id", session) ] "/mcp" in
  Alcotest.(check int) "the client ends it" 204 (status (send connect delete));
  c.sleep 0.1;
  check_ended "and its call" (Some "cancelled") ended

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

let a_day_later () =
  with_clients (fun ~sleep:_ -> serve [ Mcp.tool "a" ~description:"" (Schema.return ()) (fun _ () -> Ok []) ])
  @@ fun connect ->
  let session = start connect in
  let ping () =
    let c = send connect (in_session session (M.message ~id:(`Int 1) "ping" [])) in
    (c, status c)
  in
  let hour = 3600. in
  let c, first = ping () in
  Alcotest.(check int) "at once" 200 first;
  c.sleep (23.9 *. hour);
  Alcotest.(check int) "within a day" 200 (snd (ping ()));
  c.sleep (23.9 *. hour);
  Alcotest.(check int) "a day after the last request" 200 (snd (ping ()));
  c.sleep (24.1 *. hour);
  Alcotest.(check int) "later" 404 (snd (ping ()))

(* Requests come in on several domains, also those of the same session. *)
let on_several_domains () =
  let handler = serve [ Mcp.tool "a" ~description:"" (Schema.return ()) (fun _ () -> Ok []) ] in
  let send meth headers body = handler (Kirin.Request.make meth "/mcp" ~headers ~body) in
  let is_there session =
    let response = send `POST (M.session_headers session) (M.message ~id:(`Int 1) "ping" []) in
    Kirin.Response.status_code response = 200
  in
  let start () =
    Option.get (Kirin.Response.header "mcp-session-id" (send `POST [ M.content_type ] (M.initialize ())))
  in
  let ends session =
    Kirin.Response.status_code (send `DELETE [ ("Mcp-Session-Id", session) ] "") = 204
  in
  let shared = start () in
  let client () =
    let sessions = List.init 1000 (fun _ -> start ()) in
    List.for_all is_there sessions
    && List.for_all (fun _ -> is_there shared) sessions
    && List.for_all ends sessions
    && not (List.exists is_there sessions)
  in
  let clients = List.init 4 (fun _ -> Domain.spawn client) in
  Alcotest.(check (list bool)) "nobody loses a session" [ true; true; true; true ]
    (List.map Domain.join clients)

(* A tool may use another domain, and report from there. *)
let reports_from_another_domain () =
  let tool =
    Mcp.tool "work" ~description:"" (Schema.return ()) (fun call () ->
      Domain.join (Domain.spawn (fun () -> Mcp.progress call 1.));
      Ok [ Mcp.text "done" ])
  in
  let wire = call ~token:(`Int 1) ~headers:C.close "work" [] in
  let response = T.only_response (Test_socket.exchange (serve [ tool ]) wire) in
  match M.events (T.body response) with
  | [ report; answer ] ->
    M.check_json "the report" "1.0" (M.at "params.progress" report);
    Alcotest.(check string) "the answer" "done" (text_of answer)
  | events -> Alcotest.failf "%d events" (List.length events)

(* -- limits ----------------------------------------------------------------- *)

(* Who may not call is told so, whether the body comes or not. *)
let before_the_body () =
  let access = Mcp.access ~id:Fun.id (fun _ -> Error Mcp.Unauthenticated) in
  with_clients (fun ~sleep:_ -> serve_to access []) @@ fun connect ->
  let head = "POST /mcp HTTP/1.1\r\nHost: t\r\nContent-Type: application/json\r\nContent-Length: 1000\r\n\r\n" in
  let c = send connect head in
  (* So long the server waits for the rest of a body that nobody has read. *)
  c.sleep (Kirin.Limits.default.close +. 1.1);
  Alcotest.(check int) "refused" 401 (status c)

let a_long_body () =
  let runs = ref 0 in
  let tool = Mcp.tool "tool" ~description:"" (Schema.return ()) (fun _ () -> incr runs; Ok []) in
  let limits = { Kirin.Limits.default with body_size = 1000 } in
  with_clients ~limits (fun ~sleep:_ -> serve [ tool ]) @@ fun connect ->
  Alcotest.(check int) "as long as it may be" 200 (status (send connect (call "tool" [])));
  let long = call "tool" [ ("text", `String (String.make 1000 'x')) ] in
  Alcotest.(check int) "too long" 413 (status (send connect long));
  Alcotest.(check int) "the tool has run once" 1 !runs

let () =
  let case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "mcp over http"
    [ ( "answers",
        [ case "as JSON" as_json; case "as an event stream" as_a_stream; case "reports" reports;
          case "a slow client" a_slow_client ] );
      ( "the end of a call",
        [ case "the client leaves" the_client_leaves; case "the client takes it back" taken_back;
          case "the session ends" the_session_ends; case "another cancellation" another_cancellation ] );
      ( "several clients",
        [ case "two at a time" two_clients; case "a day later" a_day_later;
          case "on several domains" on_several_domains;
          case "reports from another domain" reports_from_another_domain ] );
      ("limits", [ case "before the body" before_the_body; case "a long body" a_long_body ]) ]
