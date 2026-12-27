(* What Kirin makes of its configuration, and what it tells a client when
   something fails, over a real connection. How a connection treats slow,
   broken and hostile clients is tested in test/http, with a clock that needs
   no waiting. *)

module T = Test_socket

(* What the failing handlers raise; it must never reach the client. *)
let secret = "secret-db-password"

let body_size = 64
let handler_time = 0.3

let config =
  { Kirin.default_config with
    limits = { Kirin.Limits.default with body_size; handler = handler_time } }

let length_of_body req = Kirin.text (string_of_int (String.length (Kirin.body req)))

let wait = Kirin.Time_compat.sleep

(* Takes longer than a handler may, and says so when it is not there soon. *)
let report req =
  let report = Kirin.Request.fork req (fun () -> wait (2. *. handler_time); "report") in
  let soon timers =
    match
      Kirin_http.Timers.within timers (handler_time /. 10.) (fun _ -> Eio.Promise.await_exn report)
    with
    | Ok _ -> "at once, the "
    | Error `Timeout -> "after a while, the "
  in
  let start = Option.fold (Kirin.Request.timers req) ~none:"no timers, the " ~some:soon in
  Kirin.Response.stream (fun send -> send start; send (Eio.Promise.await_exn report))

(* What a middleware around the router adds, the one for CORS for example: a page
   from another site can only see an error that has it. *)
let outside = "x-outside"

let add_outside = Kirin.on_response (fun _ response -> Kirin.Response.set_header outside "yes" response)

let routes =
  add_outside
  @@ Kirin.router
    [ Kirin.get "/ok" (fun _ -> Kirin.text "ok");
      Kirin.post "/echo" (fun req -> Kirin.text (Kirin.body req));
      Kirin.post "/length" length_of_body;
      Kirin.post "/length/any" (fun req ->
        Kirin.Request.set_body_limit max_int req;
        length_of_body req);
      Kirin.get "/slow" (fun _ -> wait 60.; Kirin.text "late");
      Kirin.get "/patient" (fun req ->
        Kirin.Request.set_time_limit 60. req;
        wait (2. *. handler_time);
        Kirin.text "done");
      Kirin.get "/report" report;
      Kirin.get "/boom" (fun _ -> failwith secret);
      Kirin.get "/boom/stream" (fun _ -> Kirin.stream (fun _ -> failwith secret));
      Kirin.get "/boom/late" (fun _ ->
        Kirin.stream (fun send -> send "a"; failwith secret));
      Kirin.get "/bad-header" (fun _ ->
        (* Past the constructors, which refuse it. *)
        { (Kirin.text "ok") with headers = Http.Header.of_list [ ("x", "a\r\nset-cookie: b") ] });
      Kirin.get "/seen/:name" (fun req ->
        let query = Option.value (Kirin.query "q" req) ~default:"-" in
        let from_loopback =
          match Kirin.Request.peer req with
          | `Tcp (address, _) -> address = Eio.Net.Ipaddr.V4.loopback
          | `Unix _ -> false
        in
        Kirin.text
          (String.concat " "
             [ Kirin.Request.path req; Kirin.param "name" req; query;
               Uri.to_string (Kirin.Request.uri req);
               (if from_loopback then "loopback" else "elsewhere") ])) ]

let close = "Connection: close\r\n"

let get ?(headers = "") path = Printf.sprintf "GET %s HTTP/1.1\r\nHost: t\r\n%s\r\n" path headers

let post ?(headers = "") path body =
  Printf.sprintf "POST %s HTTP/1.1\r\nHost: t\r\n%sContent-Length: %d\r\n\r\n%s" path headers
    (String.length body) body

let exchange ?(config = config) wire = T.responses (T.exchange ~config routes wire)

let check_answers what expected answers =
  Alcotest.(check (list (pair int string))) what expected
    (List.map (fun r -> (r.T.status, T.body r)) answers)

(* Without a detail there is nothing in it about the reason. *)
let problem ?detail ~status title =
  Yojson.Safe.to_string
    (`Assoc
      ([ ("title", `String title); ("status", `Int status) ]
       @ Option.fold detail ~none:[] ~some:(fun detail -> [ ("detail", `String detail) ])))

(* [wire] is answered with an error, which goes through the middlewares around the
   router if it [is_inside], and the connection serves another request if
   [goes_on]. *)
let check_error what wire ~status ~title ?detail ~is_inside ~goes_on () =
  match exchange (wire ^ get ~headers:close "/ok") with
  | [] -> Alcotest.failf "%s: no answer" what
  | error :: next ->
    Alcotest.(check (pair int string)) what (status, problem ?detail ~status title)
      (error.T.status, T.body error);
    Alcotest.(check (list (option string))) (what ^ ": headers")
      [ Some "application/problem+json"; (if is_inside then Some "yes" else None) ]
      [ T.header "content-type" error; T.header outside error ];
    check_answers (what ^ ": then") (if goes_on then [ (200, "ok") ] else []) next

let limits () =
  check_answers "a body within the limit" [ (200, "64") ]
    (exchange (post ~headers:close "/length" (String.make body_size 'x')));
  check_error "a longer body"
    (post "/length" (String.make (body_size + 1) 'x'))
    ~status:413 ~title:"Content Too Large" ~detail:"the body is longer than 64 bytes" ~is_inside:true
    ~goes_on:false ();
  check_answers "a request with its own limit" [ (200, "100000") ]
    (exchange (post ~headers:close "/length/any" (String.make 100_000 'x')));
  check_error "a slow handler" (get "/slow") ~status:504 ~title:"Gateway Timeout" ~is_inside:true
    ~goes_on:true ();
  check_answers "a handler with its own limit" [ (200, "done") ]
    (exchange (get ~headers:close "/patient"));
  check_answers "work that goes on without the handler" [ (200, "after a while, the report") ]
    (exchange (get ~headers:close "/report"))

let failing_handlers () =
  let check what path ~is_inside =
    check_error what (get path) ~status:500 ~title:"Internal Server Error" ~is_inside ~goes_on:true ()
  in
  check "a handler that raises" "/boom" ~is_inside:true;
  (* The server finds these out when it sends the response. *)
  check "a writer that raises before it sends" "/boom/stream" ~is_inside:false;
  check "a header that would split the response" "/bad-header" ~is_inside:false

(* A person gets a page, from the router and from the server. *)
let errors_for_a_browser () =
  let headers = "Accept: text/html,*/*;q=0.8\r\n" ^ close in
  let check wire status heading =
    match exchange wire with
    | [ error ] ->
      Alcotest.(check (pair int (option string))) heading (status, Some "text/html; charset=utf-8")
        (error.T.status, T.header "content-type" error);
      Alcotest.(check bool) (heading ^ " in " ^ T.body error) true (T.contains (T.body error) heading)
    | answers -> Alcotest.failf "%s: %d answers" heading (List.length answers)
  in
  check (get ~headers "/nothing") 404 "<h1>404 Not Found</h1>";
  check (get ~headers "/boom/stream") 500 "<h1>500 Internal Server Error</h1>"

(* What [f] writes to the log. The logger is not started here, so it writes at
   once. *)
let log_of f =
  let path = Filename.temp_file "kirin-server-log" ".txt" in
  Fun.protect ~finally:(fun () -> Sys.remove path) @@ fun () ->
  Out_channel.with_open_bin path (fun output ->
    Kirin.Logger.configure ~format:`Text ~output ();
    Fun.protect ~finally:(fun () -> Kirin.Logger.configure ~format:`Json ~output:stderr ()) f);
  In_channel.with_open_bin path In_channel.input_all

let check_log what wanted log =
  Alcotest.(check bool) (Printf.sprintf "%s: %S in %S" what wanted log) true (T.contains log wanted)

let occurrences text log =
  let rec count_from i =
    match T.find_from log text i with
    | None -> 0
    | Some found -> 1 + count_from (found + 1)
  in
  count_from 0

(* The reason of a failure is for the log. The query of a request is not: it can
   hold what belongs to the user alone. *)
let the_log () =
  let query = "token=a-token" in
  let check ?(routes = routes) what wire wanted =
    let log =
      log_of (fun () -> ignore (T.exchange ~config routes (wire ^ get ~headers:close "/ok") : string))
    in
    (* Once, although a middleware and the server ask for the response. *)
    Alcotest.(check int) (Printf.sprintf "%s: %S in %S" what wanted log) 1 (occurrences wanted log);
    Alcotest.(check bool) (what ^ ": no query") false (T.contains log query)
  in
  check "a handler that raises" (get ("/boom?" ^ query)) ("Failed: GET /boom: Failure(\"" ^ secret);
  check "a body that ends too early" (get ("/boom/late?" ^ query))
    ("Response cut short: GET /boom/late: Failure(\"" ^ secret);
  check "a slow handler" (get ("/slow?" ^ query)) "Too slow: GET /slow: ";
  check "a longer body" (post ("/length?" ^ query) (String.make (body_size + 1) 'x'))
    "127.0.0.1: the body is longer than 64 bytes";
  let routes =
    let find_item handler req = ignore (Kirin.param "id" req : string); handler req in
    add_outside
    @@ Kirin.router ~on_exception:(fun _ _ _ -> failwith "the alarm is broken")
         (Kirin.get "/ok" (fun _ -> Kirin.text "ok")
          :: Kirin.get "/boom" (fun _ -> failwith secret)
          :: Kirin.scope "/items" [ find_item ] [ Kirin.get "/:id" (fun _ -> Kirin.text "item") ])
  in
  check ~routes "on_exception fails: the first exception" (get ("/boom?" ^ query))
    ("Failed: GET /boom: Failure(\"" ^ secret);
  check ~routes "on_exception fails: its own" (get ("/boom?" ^ query))
    "Failed: GET /boom: Failure(\"the alarm is broken";
  check ~routes "a parameter without a route" (get ("/items?" ^ query))
    {|127.0.0.1: Kirin.param: there is no parameter "id"|}

let malformed_requests () =
  let check what wire detail =
    check_error what wire ~status:400 ~title:"Bad Request" ~detail ~is_inside:false ~goes_on:false ()
  in
  check "no host" "GET /ok HTTP/1.1\r\n\r\n" "missing, repeated or malformed Host";
  check "two lengths" "POST /echo HTTP/1.1\r\nHost: t\r\nContent-Length: 1\r\nContent-Length: 2\r\n\r\n"
    "Content-Length is repeated or is not a number"

(* With cohttp-eio, some bytes of a long body could arrive replaced by earlier
   ones. *)
let long_requests () =
  let body = String.init 200_000 (fun i -> Char.chr (32 + (i mod 95))) in
  let headers = Printf.sprintf "X-Long: %s\r\n" (String.make 6000 'h') in
  let limits = { Kirin.Limits.default with body_size = String.length body } in
  check_answers "every byte of both bodies" [ (200, body); (200, body) ]
    (exchange ~config:{ config with limits }
       (post ~headers "/echo" body ^ post ~headers:(headers ^ close) "/echo" body))

let what_a_handler_sees () =
  check_answers "the request" [ (200, "/seen/a%20b a b c d /seen/a%20b?q=c%20d loopback") ]
    (exchange (get ~headers:close "/seen/a%20b?q=c%20d"))

(* Pool, Cache and Health measure time on this clock. *)
let the_global_clock () =
  Kirin.Time_compat.clear_clock ();
  let handler _ = Kirin.text (string_of_bool (Kirin.Time_compat.has_clock ())) in
  check_answers "the server sets it" [ (200, "true") ]
    (T.responses (T.exchange handler (get ~headers:close "/")))

let an_upgrade () =
  let shout { Kirin.Response.flow; _ } =
    let r = Eio.Buf_read.of_flow ~max_size:1000 flow in
    let line = Eio.Buf_read.line r in
    Eio.Flow.copy_string (String.uppercase_ascii line) flow
  in
  let handler _ = Kirin.Response.upgrade ~protocol:"shout" ~headers:[ ("x-a", "b") ] shout in
  let out = T.exchange handler (get ~headers:"Connection: Upgrade\r\nUpgrade: shout\r\n" "/" ^ "hello\n") in
  let expected =
    "HTTP/1.1 101 Switching Protocols\r\nupgrade: shout\r\nx-a: b\r\nx-request-id: "
  in
  Alcotest.(check bool) (Printf.sprintf "the head: %S" out) true
    (String.starts_with ~prefix:expected out && T.contains out "\r\nconnection: upgrade\r\n");
  Alcotest.(check bool) "the protocol" true (String.ends_with ~suffix:"\r\n\r\nHELLO" out)

(* Through the router and the middlewares, which must leave the response as it
   is. The frames of the client are the example of RFC 6455 §5.7 and an empty
   Close frame. *)
let a_websocket () =
  let echo req =
    Kirin.Websocket.upgrade ~protocols:[ Kirin.param "protocol" req ] req (fun ws ->
      Kirin.Websocket.iter (Kirin.Websocket.send ws) ws)
  in
  let handler =
    Kirin.pipeline
      [ Kirin.cors `Any; Kirin.compress ~min_size:0; Kirin.etag ]
      (Kirin.router [ Kirin.get "/echo/:protocol" echo ])
  in
  let headers =
    "Upgrade: websocket\r\nConnection: Upgrade\r\nOrigin: http://t\r\nAccept-Encoding: gzip\r\n\
     Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\n\
     Sec-WebSocket-Protocol: chat\r\n"
  in
  let hello = "\x81\x85\x37\xfa\x21\x3d\x7f\x9f\x4d\x51\x58" and bye = "\x88\x80\x00\x00\x00\x00" in
  let out = ref "" in
  let log = log_of (fun () -> out := T.exchange handler (get ~headers "/echo/chat" ^ hello ^ bye)) in
  let head_end = Option.get (T.find_from !out "\r\n\r\n" 0) + 4 in
  (match T.responses ~meths:[ "HEAD" ] (String.sub !out 0 head_end) with
   | [ answer ] ->
     Alcotest.(check int) "status" 101 answer.T.status;
     Alcotest.(check (option string)) "protocol" (Some "chat")
       (T.header "sec-websocket-protocol" answer);
     Alcotest.(check (option string)) "nothing is compressed" None
       (T.header "content-encoding" answer)
   | answers -> Alcotest.failf "%d answers" (List.length answers));
  Alcotest.(check string) "the frames" "\x81\x05Hello\x88\x00"
    (String.sub !out head_end (String.length !out - head_end));
  Alcotest.(check bool) ("no failure is logged: " ^ log) false (T.contains log "ERROR")

(* Middlewares leave an event stream alone. *)
let an_event_stream () =
  let hub = Kirin.Hub.create () in
  let position = Kirin.Hub.position (Kirin.Hub.subscribe hub) in
  List.iter (Kirin.Hub.publish hub) [ "one"; "two" ];
  Kirin.Hub.close hub;
  let events req =
    Kirin.Sse.follow hub req
      ~snapshot:(fun () -> Alcotest.fail "the client has missed nothing")
      ~event:(fun number -> Some (Kirin.Sse.event "number" number))
  in
  let handler =
    Kirin.pipeline
      [ Kirin.cors `Any; Kirin.compress ~min_size:0; Kirin.etag ]
      (Kirin.router [ Kirin.get "/events" events ])
  in
  let headers =
    Printf.sprintf "%sAccept-Encoding: gzip\r\nLast-Event-ID: %s\r\n" close position
  in
  let out = ref "" in
  let log = log_of (fun () -> out := T.exchange handler (get ~headers "/events")) in
  (match T.responses ~meths:[ "GET" ] !out with
   | [ answer ] ->
     Alcotest.(check int) "status" 200 answer.T.status;
     Alcotest.(check (option string)) "nothing is compressed" None
       (T.header "content-encoding" answer);
     Alcotest.(check (list string)) "the events"
       [ "event: number"; "data: one"; "event: number"; "data: two" ]
       (List.filter
          (fun line -> line <> "" && not (String.starts_with ~prefix:"id: " line))
          (String.split_on_char '\n' (T.body answer)))
   | answers -> Alcotest.failf "%d answers" (List.length answers));
  Alcotest.(check bool) ("no failure is logged: " ^ log) false (T.contains log "ERROR")

let listen ~sw net = Eio.Net.listen net ~sw ~backlog:8 (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))

(* [response], and [open_] counts the clients that get its body at the moment. *)
let counted open_ (response : Kirin.Response.t) =
  match response.body with
  | String _ | Upgrade _ | Problem _ -> Alcotest.fail "not a stream"
  | Stream { length; write } ->
    let write streamed =
      incr open_;
      Fun.protect ~finally:(fun () -> decr open_) (fun () -> write streamed)
    in
    { response with body = Stream { length; write } }

(* One client of a hub has left, and another one takes nothing. Nobody waits for
   them (#147). *)
let clients_that_hold_nobody_up () =
  (* Together more than the buffers of a connection can take. *)
  let events = 4000 and size = 4000 in
  let data i = Printf.sprintf "%d %s" i (String.make size 'x') in
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 30. @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  let socket = listen ~sw net in
  let hub = Kirin.Hub.create ~keep:events () in
  let open_ = ref 0 in
  let handler req =
    counted open_ (Kirin.Sse.follow hub req ~snapshot:(fun () -> []) ~event:Option.some)
  in
  let follow () =
    let flow = Eio.Net.connect ~sw net (Eio.Net.listening_addr socket) in
    Eio.Flow.copy_string (get ~headers:close "/") flow;
    flow
  in
  let rec await_open n = if !open_ <> n then (wait 0.01; await_open n) in
  Eio.Fiber.first
    (fun () -> Kirin.Server.serve ~env ~socket handler)
    (fun () ->
      let gone = follow () in
      let (_ : _ Eio.Net.stream_socket) = follow () in
      let good = follow () in
      await_open 3;
      Eio.Flow.close gone;
      await_open 2;
      for i = 1 to events do Kirin.Hub.publish hub (Kirin.Sse.data (data i)) done;
      Kirin.Hub.close hub;
      match T.responses ~meths:[ "GET" ] (Eio.Flow.read_all good) with
      | [ answer ] ->
        let got =
          String.split_on_char '\n' (T.body answer)
          |> List.filter_map (fun line ->
            if String.starts_with ~prefix:"data: " line then
              Some (String.sub line 6 (String.length line - 6))
            else None)
        in
        Alcotest.(check int) "as many events as were published" events (List.length got);
        Alcotest.(check bool) "each as it was" true (got = List.init events (fun i -> data (i + 1)));
        Alcotest.(check int) "the client that takes nothing was held up" 1 !open_
      | answers -> Alcotest.failf "%d answers" (List.length answers))

(* With one connection allowed, the second client waits for the first to
   leave. *)
let connections_at_the_limit () =
  let config = { config with max_connections = 1 } in
  let log =
    log_of @@ fun () ->
    Eio_main.run @@ fun env ->
    let net = Eio.Stdenv.net env in
    Eio.Switch.run @@ fun sw ->
    let socket = listen ~sw net in
    let connect () = Eio.Net.connect ~sw net (Eio.Net.listening_addr socket) in
    Eio.Fiber.first
      (fun () -> Kirin.Server.serve ~config ~env ~socket routes)
      (fun () ->
        let first = connect () in
        Eio.Flow.copy_string (get "/ok") first;
        ignore (Eio.Flow.single_read first (Cstruct.create 1000) : int);
        let second = connect () in
        Eio.Flow.copy_string (get ~headers:close "/ok") second;
        let answer = Eio.Fiber.fork_promise ~sw (fun () -> Eio.Flow.read_all second) in
        wait 0.2;
        Alcotest.(check bool) "the second waits" false (Eio.Promise.is_resolved answer);
        Eio.Flow.close first;
        check_answers "and is served" [ (200, "ok") ]
          (T.responses (Eio.Promise.await_exn answer)))
  in
  check_log "the operator learns of it" "1 connections are open" log

(* A request that is being worked on gets its response, which ends the connection.
   The connection knows that the server stops no later than the handler does. *)
let stopping () =
  let check name work =
    Eio_main.run @@ fun env ->
    let net = Eio.Stdenv.net env in
    Eio.Switch.run @@ fun sw ->
    let stop, set_stop = Eio.Promise.create () in
    let handler req =
      Eio.Promise.resolve set_stop ();
      work ();
      Kirin.text (if Kirin.Request.server_is_leaving req then "the last one" else "not the last one")
    in
    let socket = listen ~sw net in
    let answer =
      Eio.Fiber.fork_promise ~sw (fun () ->
        let flow = Eio.Net.connect ~sw net (Eio.Net.listening_addr socket) in
        Eio.Flow.copy_string (get "/") flow;
        let received = Eio.Flow.read_all flow in
        Eio.Flow.close flow;
        received)
    in
    Kirin.Server.serve ~stop ~env ~socket handler;
    let responses = T.responses (Eio.Promise.await_exn answer) in
    check_answers name [ (200, "the last one") ] responses;
    Alcotest.(check (list (option string))) (name ^ ", which says so") [ Some "close" ]
      (List.map (T.header "connection") responses)
  in
  check "at once" ignore;
  check "a little later" (fun () -> wait 0.1)

(* -- Kirin.run --------------------------------------------------------------

   The rest is in test/lifecycle, where the server is a process of its own. *)

let in_a_switch fn = Eio_main.run @@ fun env -> Eio.Switch.run @@ fun sw -> fn ~sw ~env

(* Serves [handler] while [client address] runs. *)
let serving ~sw ~env ~config handler client =
  let stop, set_stop = Eio.Promise.create () in
  let address, set_address = Eio.Promise.create () in
  let result =
    Eio.Fiber.fork_promise ~sw (fun () ->
      Fun.protect
        ~finally:(Eio.Promise.resolve set_stop)
        (fun () -> client ~sw ~net:(Eio.Stdenv.net env) (Eio.Promise.await address)))
  in
  Kirin.run ~config ~port:0 ~stop ~on_ready:(Eio.Promise.resolve set_address) ~sw ~env handler;
  Eio.Promise.await_exn result

let while_running ?(config = config) handler client =
  in_a_switch @@ fun ~sw ~env -> serving ~sw ~env ~config handler client

let ask ~sw ~net address wire =
  let flow = Eio.Net.connect ~sw net address in
  Eio.Flow.copy_string wire flow;
  T.responses (Eio.Flow.read_all flow)

let a_free_port () =
  while_running routes @@ fun ~sw ~net address ->
  (match address with
   | `Tcp (host, port) ->
     Alcotest.(check bool) "only this machine can ask" true (host = Eio.Net.Ipaddr.V4.loopback);
     Alcotest.(check bool) "its real number" true (port > 0)
   | `Unix _ -> Alcotest.fail "not a port");
  check_answers "it answers there" [ (200, "ok") ] (ask ~sw ~net address (get ~headers:close "/ok"))

(* Someone else decides when the server stops, so the signals are not its
   business. *)
let signals_with_stop () =
  let before = Sys.signal Sys.sigterm Signal_ignore in
  Fun.protect ~finally:(fun () -> Sys.set_signal Sys.sigterm before) @@ fun () ->
  while_running routes @@ fun ~sw:_ ~net:_ _ ->
  Alcotest.(check bool) "SIGTERM is as it was" true
    (Sys.signal Sys.sigterm Signal_ignore = Signal_ignore)

(* Somebody stops it before it listens. All that matters is that it returns. *)
let stopped_at_once () =
  in_a_switch @@ fun ~sw ~env ->
  Kirin.run ~config ~port:0 ~stop:(Eio.Promise.create_resolved ()) ~sw ~env routes
    ~on_ready:(fun _ -> ())

(* A signal is for the whole program: it has to end, unless it says that it goes on. *)
let after_a_signal () =
  let before = Sys.signal Sys.sigterm Signal_ignore in
  let alarm () = (Unix.getitimer ITIMER_REAL).it_value in
  let run on_ready =
    in_a_switch @@ fun ~sw ~env -> Kirin.run ~config ~port:0 ~sw ~env routes ~on_ready
  in
  let stop_at_once _ = Unix.kill (Unix.getpid ()) Sys.sigterm in
  Fun.protect
    ~finally:(fun () -> Kirin.Server.go_on (); Sys.set_signal Sys.sigterm before)
    (fun () ->
      run stop_at_once;
      Alcotest.(check bool) "it has only so much time" true
        (alarm () > 0. && alarm () <= config.cleanup);
      run (fun _ -> Alcotest.fail "another server begins");
      Kirin.Server.go_on ();
      Alcotest.(check (float 0.)) "there is no alarm" 0. (alarm ());
      Alcotest.(check bool) "the signal is as it was" true
        (Sys.signal Sys.sigterm Signal_ignore = Signal_ignore);
      let has_begun = ref false in
      run (fun address -> has_begun := true; stop_at_once address);
      Alcotest.(check bool) "a server can run again" true !has_begun)

let work_in_the_background () =
  let began = ref false and done_ = ref false in
  let handler req =
    Kirin.Request.background req (fun () -> began := true; wait 0.1; done_ := true);
    Kirin.Request.background req (fun () -> failwith secret);
    Kirin.text (Printf.sprintf "%b %b" !began !done_)
  in
  let answers = ref [] in
  let log =
    log_of (fun () ->
      while_running handler (fun ~sw ~net address ->
        answers := ask ~sw ~net address (get ~headers:close "/")))
  in
  check_answers "it has begun, and nobody waits for it" [ (200, "true false") ] !answers;
  Alcotest.(check bool) "only the server, at its end" true !done_;
  check_log "a failure is reported" ("Failed in the background: Failure(\"" ^ secret) log

(* It ends with the server, when that has waited long enough. What it makes of its
   cancellation does not matter to the server. *)
let endless_work () =
  let handler req =
    Kirin.Request.background req Eio.Fiber.await_cancel;
    Kirin.Request.background req (fun () ->
      Fun.protect Eio.Fiber.await_cancel ~finally:Eio.Fiber.yield);
    Kirin.text "ok"
  in
  let log =
    log_of (fun () ->
      while_running ~config:{ config with grace = 0.1 } handler (fun ~sw ~net address ->
        ignore (ask ~sw ~net address (get ~headers:close "/") : T.response list)))
  in
  check_log "the operator learns of it" "Cancelling what did not end within 0.1s" log;
  check_log "also of a failure on the way" "Failed in the background: Fun.Finally_raised" log;
  Alcotest.(check bool) ("a cancellation is no failure: " ^ log) false
    (T.contains log "Failed in the background: Cancelled")

(* The handler was in the middle of something that cannot be cancelled. *)
let work_that_comes_too_late () =
  let at_work, set_at_work = Eio.Promise.create () in
  let handler req =
    Eio.Promise.resolve set_at_work ();
    Eio.Cancel.protect (fun () -> wait 0.2);
    Kirin.Request.background req (fun () -> Alcotest.fail "it is done");
    Kirin.text "ok"
  in
  let log =
    log_of (fun () ->
      while_running ~config:{ config with grace = 0.05 } handler (fun ~sw ~net address ->
        Eio.Flow.copy_string (get "/") (Eio.Net.connect ~sw net address);
        Eio.Promise.await at_work))
  in
  check_log "the operator learns of it" "Not done in the background" log

(* Such as one in the network that is gone. The server ends meanwhile, too. *)
let a_disk_that_hangs () =
  Temp_files.with_files [ ("report.txt", "42") ] @@ fun dir ->
  (* This one does not look at the disk before it sends the file. *)
  let files = Kirin.Static.load_exn ~memory:0 ~at:"/files" dir in
  let handler =
    Kirin.static files
    @@ Kirin.router
         [ Kirin.get "/" (fun _ -> Kirin.text "ok");
           Kirin.get "/report" (Kirin.file (Filename.concat dir "report.txt")) ]
  in
  in_a_switch @@ fun ~sw ~env ->
  Hanging_disk.while_it_hangs @@ fun _ ->
  serving ~sw ~env ~config handler @@ fun ~sw ~net address ->
  let check what expected path =
    Alcotest.(check (list int)) what [ expected ]
      (List.map (fun r -> r.T.status) (ask ~sw ~net address (get ~headers:close path)))
  in
  check "a page without a file" 200 "/";
  check "a file, when the time of its handler is over" 504 "/report";
  check "one that is read while it is sent" 504 "/files/report.txt"

(* While the server looks up the address of its host, for example. *)
let a_stop_that_comes_first () =
  in_a_switch @@ fun ~sw ~env ->
  Kirin.run ~config ~port:0 ~stop:(Eio.Promise.create_resolved ()) ~sw ~env routes

(* [on_ready] can say that the program does not want to go on. *)
let failing_on_ready () =
  match
    in_a_switch @@ fun ~sw ~env ->
    Kirin.run ~config ~port:0 ~sw ~env routes ~on_ready:(fun _ -> failwith "no")
  with
  | () -> Alcotest.fail "it went on"
  | exception Failure why -> Alcotest.(check string) "why" "no" why

(* Who has called [run] may give up, while its switch goes on. *)
let a_run_that_is_cancelled () =
  in_a_switch @@ fun ~sw ~env ->
  let address, set_address = Eio.Promise.create () in
  Eio.Fiber.first
    (fun () ->
      Kirin.run ~config ~port:0 ~on_ready:(Eio.Promise.resolve set_address) ~sw ~env routes)
    (fun () -> ignore (Eio.Promise.await address : Eio.Net.Sockaddr.stream));
  match Eio.Net.connect ~sw (Eio.Stdenv.net env) (Eio.Promise.await address) with
  | (_ : _ Eio.Net.stream_socket) -> Alcotest.fail "it still listens"
  | exception Eio.Io (Eio.Net.E (Connection_failure (Refused _)), _) -> ()

(* Without brackets nobody could tell where the port begins. Not every machine has this
   address. *)
let an_address_of_ipv6 () =
  let said = ref [] in
  Kirin.Logger.redirect (fun { message; _ } -> said := message :: !said);
  Fun.protect ~finally:(fun () -> Kirin.Logger.configure ~output:stderr ()) @@ fun () ->
  in_a_switch @@ fun ~sw ~env ->
  let stop, set_stop = Eio.Promise.create () in
  let rec await_announcement () =
    match List.find_opt (fun line -> T.contains line "running on") !said with
    | Some line -> line
    | None -> Eio.Time.sleep (Eio.Stdenv.clock env) 0.01; await_announcement ()
  in
  let check_announcement line =
    match Scanf.sscanf line "🦒 Kirin running on http://[::1]:%d%!" Fun.id with
    | port -> Alcotest.(check bool) "its real port" true (port > 0)
    | exception (Scanf.Scan_failure _ | Failure _ | End_of_file) -> Alcotest.fail line
  in
  match
    Eio.Fiber.both
      (fun () -> Kirin.run ~config ~host:"::1" ~port:0 ~stop ~sw ~env routes)
      (fun () -> check_announcement (await_announcement ()); Eio.Promise.resolve set_stop ())
  with
  | () -> ()
  | exception Kirin.Server.Cannot_listen { error = System (EADDRNOTAVAIL | EAFNOSUPPORT); _ } ->
    Alcotest.skip ()

let addresses_that_cannot_be_used () =
  let check what config expected =
    match in_a_switch @@ fun ~sw ~env -> Kirin.run ~config ~sw ~env routes with
    | () -> Alcotest.failf "%s: it listens" what
    | exception Kirin.Server.Cannot_listen { host; port; error } ->
      Alcotest.(check bool) what true
        ((host, port, error) = (config.Kirin.Server.host, config.port, expected))
  in
  let other = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close other) @@ fun () ->
  Unix.bind other (ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen other 1;
  let taken =
    match Unix.getsockname other with ADDR_INET (_, port) -> port | ADDR_UNIX _ -> 0
  in
  check "a port that is taken" { config with port = taken } (System EADDRINUSE);
  check "a name without an address" { config with host = ""; port = 0 } Unknown_host

let settings_that_make_no_sense () =
  let check what config =
    match in_a_switch @@ fun ~sw ~env -> Kirin.run ~config ~sw ~env routes with
    | () -> Alcotest.failf "%s: it went on" what
    | exception Invalid_argument why ->
      if not (T.contains why what) then Alcotest.failf "%S does not name %s" why what
  in
  let good = Kirin.default_config in
  check "port" { good with port = -1 };
  check "port" { good with port = 65536 };
  check "backlog" { good with backlog = 0 };
  check "domains" { good with domains = 0 };
  check "max_connections" { good with max_connections = 0 };
  check "max_requests" { good with max_requests = 0 };
  check "max_unsent" { good with max_unsent = 0 };
  check "notice" { good with notice = -1. };
  check "grace" { good with grace = Float.nan };
  check "cleanup" { good with cleanup = 0. }

(* A request that a test makes by hand. *)
let requests_without_a_connection () =
  let request = Kirin.Request.make `HEAD "/seen/a?q=b" ~headers:[ ("x", "y") ] ~body:"text" in
  let answer = routes (Kirin.Request.with_meth `GET request) in
  Alcotest.(check string) "it goes through the routes" "/seen/a a b /seen/a?q=b loopback"
    (Kirin.Response.body_to_string answer);
  Alcotest.(check (option string)) "headers" (Some "y") (Kirin.Request.header "X" request);
  Alcotest.(check string) "the body" "text" (Kirin.Request.body request);
  let forked fn = Eio.Promise.peek (Kirin.Request.fork request fn) in
  Alcotest.(check bool) "work that would go on is done" true (forked (fun () -> 1) = Some (Ok 1));
  Alcotest.(check bool) "or has failed" true
    (forked (fun () -> failwith secret) = Some (Error (Failure secret)));
  Alcotest.(check bool) "no timers" true (Option.is_none (Kirin.Request.timers request));
  match Kirin.Request.make `GET "/a/../b" with
  | _ -> Alcotest.fail "the server would refuse this target"
  | exception Invalid_argument _ -> ()

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "Server"
    [ ( "server",
        [ case "limits" limits;
          case "handlers that fail" failing_handlers;
          case "errors for a browser" errors_for_a_browser;
          case "the log" the_log;
          case "malformed requests" malformed_requests;
          case "long requests" long_requests;
          case "what a handler sees" what_a_handler_sees;
          case "the global clock" the_global_clock;
          case "an upgrade" an_upgrade;
          case "a WebSocket" a_websocket;
          case "an event stream" an_event_stream;
          case "clients that hold nobody up" clients_that_hold_nobody_up;
          case "connections at the limit" connections_at_the_limit;
          case "stopping" stopping;
          case "requests without a connection" requests_without_a_connection ] );
      ( "run",
        [ case "a free port" a_free_port;
          case "signals are left to the caller" signals_with_stop;
          case "stopped at once" stopped_at_once;
          case "after a signal" after_a_signal;
          case "work in the background" work_in_the_background;
          case "work without end" endless_work;
          case "work that comes too late" work_that_comes_too_late;
          case "a disk that hangs" a_disk_that_hangs;
          case "a stop that comes first" a_stop_that_comes_first;
          case "on_ready fails" failing_on_ready;
          case "a run that is cancelled" a_run_that_is_cancelled;
          case "an address of IPv6" an_address_of_ipv6;
          case "addresses that cannot be used" addresses_that_cannot_be_used;
          case "settings that make no sense" settings_that_make_no_sense ] ) ]
