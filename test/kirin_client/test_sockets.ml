(* The client and real servers on this machine. Those with TLS are in test_authorities.ml. *)

module Client = Kirin_client

let plain_response (response : _ Client.response) =
  Http.Status.to_int response.status, response.body

let error = Alcotest.testable (Fmt.of_to_string Client.Error.to_string) ( = )

let check_outcome name expected result =
  Alcotest.(check (result (pair int string) error)) name expected (Result.map plain_response result)

(* [serve env socket] is the server. [fn env port] talks to it. *)
let with_server serve fn =
  Scripted_server.in_a_minute @@ fun () ->
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let address = `Tcp (Eio.Net.Ipaddr.V4.loopback, 0) in
  let socket = Eio.Net.listen env#net ~sw ~backlog:128 address in
  let port =
    match Eio.Net.listening_addr socket with
    | `Tcp (_, port) -> port
    | `Unix _ -> failwith "this is no TCP"
  in
  Eio.Fiber.first
    (fun () ->
      serve env socket;
      failwith "the server has stopped")
    (fun () -> fn env port)

let with_client env ?limits ?trust ?allow fn =
  Eio.Switch.run @@ fun sw -> fn (Client.create ~sw ~env ?limits ?trust ?allow ())

let hello = "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nhello"

(* [answer line] for each request that begins with [line], in one piece. The second result
   is the number of connections so far. *)
let answers answer =
  let connections = ref 0 in
  let serve _env socket =
    Eio.Net.run_server socket ~on_error:ignore (fun flow _ ->
      incr connections;
      let reader = Eio.Buf_read.of_flow flow ~max_size:10_000 in
      let rec go () =
        let line = Eio.Buf_read.line reader in
        while Eio.Buf_read.line reader <> "" do () done;
        Eio.Flow.write flow [ Cstruct.of_string (answer line) ];
        go ()
      in
      try go () with End_of_file -> ())
  in
  serve, connections

(* {1 The server of Kirin} *)

let form req =
  match Kirin.form_body req with
  | Ok fields -> Kirin.text (String.concat ";" (List.map (fun (name, value) -> name ^ "=" ^ value) fields))
  | Error _ -> Kirin.bad_request ()

let json req =
  match Kirin.json_body req with
  | Ok value -> Kirin.json (`Assoc [ "got", value ])
  | Error _ -> Kirin.bad_request ()

let count_to_three _ =
  Kirin.Sse.stream (fun send ->
    for i = 1 to 3 do
      send (Kirin.Sse.with_id (string_of_int i) (Kirin.Sse.event "count" (string_of_int i)))
    done)

let routes =
  Kirin.router
    [
      Kirin.get "/" (fun req -> Kirin.text (Option.value (Kirin.query "q" req) ~default:"hello"));
      Kirin.post "/echo" (fun req -> Kirin.text (Kirin.body req));
      Kirin.post "/form" form;
      Kirin.post "/json" json;
      Kirin.get "/events" count_to_three;
      Kirin.get "/away" (fun _ -> Kirin.redirect "/");
    ]

let kirin ?(limits = Kirin.default_config.limits) () env socket =
  Kirin.Server.serve ~config:{ Kirin.default_config with limits } ~env ~socket routes

let url port path = Printf.sprintf "http://127.0.0.1:%d%s" port path

let what_kirin_answers () =
  with_server (kirin ()) @@ fun env port ->
  with_client env @@ fun client ->
  let url = url port in
  check_outcome "a GET" (Ok (200, "hello")) (Client.get client (url "/"));
  check_outcome "a query" (Ok (200, "a b&c=d/\xc3\xa9"))
    (Client.get client (url "/") ~query:[ "q", "a b&c=d/\xc3\xa9" ]);
  check_outcome "a HEAD" (Ok (200, "")) (Client.request client `HEAD (url "/"));
  check_outcome "a form" (Ok (200, "a=1 + 1;b=&="))
    (Client.post client (url "/form") ~body:(Client.form [ "a", "1 + 1"; "b", "&=" ]));
  check_outcome "JSON" (Ok (200, {|{"got":[1,"a"]}|}))
    (Client.post client (url "/json") ~body:(Client.json (`List [ `Int 1; `String "a" ])));
  check_outcome "a redirect" (Ok (200, "hello")) (Client.get client (url "/away") ~redirects:1);
  (match Client.get client (url "/nothing") with
   | Ok { status = `Not_found; _ } -> ()
   | Ok _ -> Alcotest.fail "there is something"
   | Error e -> Alcotest.fail (Client.Error.to_string e));
  let long = String.init 3_000_000 (fun i -> Char.chr (i * 7 mod 256)) in
  match Client.post client (url "/echo") ~body:{ content_type = "a/b"; bytes = long } with
  | Ok response -> Alcotest.(check bool) "three megabytes" true (response.body = long)
  | Error e -> Alcotest.fail (Client.Error.to_string e)

let events () =
  with_server (kirin ()) @@ fun env port ->
  with_client env @@ fun client ->
  let seen = ref [] in
  let result =
    Client.with_response client `GET (url port "/events") (fun (response : _ Client.response) ->
      Client.Events.iter (fun event -> seen := event :: !seen) (Client.Events.of_body response.body))
  in
  Alcotest.(check (result unit error)) "they end" (Ok ()) result;
  let expected =
    List.map
      (fun i -> { Client.Events.event = "count"; data = i; id = Some i })
      [ "1"; "2"; "3" ]
  in
  Alcotest.(check bool) "all of them, in order" true (List.rev !seen = expected)

(* The server says no before it has read the body. *)
let too_long_for_the_server () =
  let limits = { Kirin.default_config.limits with body_size = 1000 } in
  with_server (kirin ~limits ()) @@ fun env port ->
  with_client env @@ fun client ->
  let body = { Client.content_type = "a/b"; bytes = String.make 20_000_000 'x' } in
  for _ = 1 to 3 do
    match Client.post client (url port "/echo") ~body with
    | Ok response -> Alcotest.(check int) "413" 413 (Http.Status.to_int response.status)
    | Error e -> Alcotest.fail (Client.Error.to_string e)
  done

let closed_while_idle () =
  let limits = { Kirin.default_config.limits with idle = 0.1 } in
  with_server (kirin ~limits ()) @@ fun env port ->
  with_client env @@ fun client ->
  for _ = 1 to 3 do
    check_outcome "a POST" (Ok (200, "once"))
      (Client.post client (url port "/echo") ~body:{ content_type = "a/b"; bytes = "once" });
    Eio.Time.sleep env#clock 0.3
  done

(* Each request has a text of its own, and gets that back. *)
let several_domains () =
  let domains = 4 and fibers = 8 and requests = 25 in
  with_server (kirin ()) @@ fun env port ->
  with_client env @@ fun client ->
  let ask domain fiber () =
    for i = 1 to requests do
      let bytes = Printf.sprintf "%d %d %d" domain fiber i in
      match Client.post client (url port "/echo") ~body:{ content_type = "a/b"; bytes } with
      | Ok response -> if response.body <> bytes then failwith ("somebody else's: " ^ response.body)
      | Error e -> failwith (Client.Error.to_string e)
    done
  in
  Eio.Fiber.all
    (List.init domains (fun domain () ->
       Eio.Domain_manager.run env#domain_mgr (fun () ->
         Eio.Fiber.all (List.init fibers (ask domain)))))

(* The function runs in the domain of the call, and so may what it reads. *)
let a_body_in_another_domain () =
  with_server (kirin ()) @@ fun env port ->
  with_client env @@ fun client ->
  let same =
    Eio.Domain_manager.run env#domain_mgr (fun () ->
      let here = Domain.self () in
      Client.with_response client `GET (url port "/") (fun (response : _ Client.response) ->
        Client.Body.to_string response.body, Domain.self () = here))
  in
  Alcotest.(check (result (pair string bool) error)) "it is read there" (Ok ("hello", true)) same

(* The fibers in this domain open the connections and look after them. While something
   computes here, a request of another domain waits no longer than for any connection. *)
let the_domain_of_the_client_is_busy () =
  with_server (kirin ()) @@ fun env port ->
  with_client env @@ fun client ->
  let get ?limits () = Client.get client (url port "/") ?limits in
  let one_is_idle, set_one_is_idle = Eio.Promise.create () in
  let is_busy = Atomic.make false in
  let in_another_domain () =
    Eio.Domain_manager.run env#domain_mgr (fun () ->
      let before = get () in
      Eio.Promise.resolve set_one_is_idle ();
      while not (Atomic.get is_busy) do Domain.cpu_relax () done;
      before, get () ~limits:{ Client.Limits.default with connect = 0.2 })
  in
  let (before, meanwhile), () =
    Eio.Fiber.pair in_another_domain (fun () ->
      Eio.Promise.await one_is_idle;
      Atomic.set is_busy true;
      Unix.sleepf 1.)
  in
  check_outcome "before" (Ok (200, "hello")) before;
  check_outcome "meanwhile" (Error { reason = Timed_out Connect; sent = false }) meanwhile;
  check_outcome "after that" (Ok (200, "hello")) (get ())

let the_client_ends () =
  let has_come, set_has_come = Eio.Promise.create () in
  let never_answers _env socket =
    Eio.Net.run_server socket ~on_error:ignore (fun flow _ ->
      ignore (Eio.Buf_read.(line (of_flow flow ~max_size:10_000)) : string);
      Eio.Promise.resolve set_has_come ();
      Eio.Fiber.await_cancel ())
  in
  with_server never_answers @@ fun env port ->
  Eio.Switch.run @@ fun sw ->
  let running =
    with_client env @@ fun client ->
    let running =
      Eio.Fiber.fork_promise ~sw (fun () ->
        Eio.Domain_manager.run env#domain_mgr (fun () -> Client.get client (url port "/")))
    in
    Eio.Promise.await has_come;
    running
  in
  check_outcome "a request of another domain" (Error { reason = Client_closed; sent = true })
    (Eio.Promise.await_exn running)

(* {1 What the client has not read yet} *)

(* It gets this much with the head of a response. *)
let first_read = 4096

(* What is behind a response belongs to no request. The next one goes out at once, and
   nobody has looked at the connection since. *)
let behind_a_redirect () =
  let redirect =
    let start = "HTTP/1.1 302 Found\r\nLocation: /next\r\nContent-Length: 0\r\nX-Rest: " in
    let stop = "\r\n\r\n" in
    start ^ String.make (first_read - String.length start - String.length stop) 'x' ^ stop
  in
  let serve, connections =
    answers (function
      | "GET / HTTP/1.1" -> redirect ^ "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nWRONG"
      | _ -> hello)
  in
  with_server serve @@ fun env port ->
  with_client env @@ fun client ->
  check_outcome "the answer to the next request" (Ok (200, "hello"))
    (Client.get client (url port "/") ~redirects:1);
  Alcotest.(check int) "it came over another connection" 2 !connections

let a_rest_that_has_arrived () =
  let length = 60_000 in
  let serve, connections =
    answers (fun _ ->
      Printf.sprintf "HTTP/1.1 200 OK\r\nContent-Length: %d\r\n\r\n%s" length
        (String.make length 'x'))
  in
  with_server serve @@ fun env port ->
  with_client env @@ fun client ->
  for _ = 1 to 2 do
    Alcotest.(check (result unit error)) "nobody reads it" (Ok ())
      (Client.with_response client `GET (url port "/") (fun _ -> Eio.Time.sleep env#clock 0.1))
  done;
  Alcotest.(check int) "one connection for both" 1 !connections

(* {1 The operating system} *)

(* This name may have two addresses, and the server listens at one of them. *)
let localhost () =
  with_server (kirin ()) @@ fun env port ->
  let url = Printf.sprintf "http://localhost:%d/" port in
  with_client env (fun client ->
    check_outcome "by its name" (Ok (200, "hello")) (Client.get client url));
  with_client env ~allow:Client.Address.is_public (fun client ->
    check_outcome "from outside" (Error { reason = Forbidden_address; sent = false })
      (Client.get client url))

let nobody_there () =
  (* A port that was free a moment ago. *)
  let port = with_server (kirin ()) (fun _ port -> port) in
  Eio_main.run @@ fun env ->
  with_client env @@ fun client ->
  match Client.get client (url port "/") with
  | Error
      ({ reason = Cannot_connect (Eio.Io (Eio.Net.E (Connection_failure (Refused _)), _)); sent = false }
       as error) -> Test_errors.check_one_line "nobody there" error
  | Error e -> Alcotest.fail (Client.Error.to_string e)
  | Ok _ -> Alcotest.fail "a response from nobody"

let tests =
  [
    Alcotest.test_case "what Kirin answers" `Quick what_kirin_answers;
    Alcotest.test_case "events" `Quick events;
    Alcotest.test_case "a body that is too long for the server" `Quick too_long_for_the_server;
    Alcotest.test_case "closed while it is idle" `Quick closed_while_idle;
    Alcotest.test_case "several domains" `Quick several_domains;
    Alcotest.test_case "a body in another domain" `Quick a_body_in_another_domain;
    Alcotest.test_case "the domain of the client is busy" `Quick
      the_domain_of_the_client_is_busy;
    Alcotest.test_case "the client ends" `Quick the_client_ends;
    Alcotest.test_case "what is behind a redirect" `Quick behind_a_redirect;
    Alcotest.test_case "a rest that has arrived" `Quick a_rest_that_has_arrived;
    Alcotest.test_case "localhost" `Quick localhost;
    Alcotest.test_case "nobody there" `Quick nobody_there;
  ]
