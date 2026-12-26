(* The client and real servers on this machine: that of Kirin, and one with TLS. *)

module Client = Kirin_client

let plain_response (response : _ Client.response) =
  Http.Status.to_int response.status, response.body

let error = Alcotest.testable (Fmt.of_to_string Client.Error.to_string) ( = )

let check_outcome name expected result =
  Alcotest.(check (result (pair int string) error)) name expected (Result.map plain_response result)

let seconds_for_a_test = 60

(* If a test hangs, the alarm ends the program: a cancellation would wait for the
   connection that hangs. *)
let in_time fn =
  let alarm seconds = ignore (Unix.alarm seconds : int) in
  alarm seconds_for_a_test;
  Fun.protect fn ~finally:(fun () -> alarm 0)

(* [serve env socket] is the server. [fn env port] talks to it. *)
let with_server serve fn =
  in_time @@ fun () ->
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
  | Error { reason = Cannot_connect (Eio.Io (Eio.Net.E (Connection_failure (Refused _)), _)); sent = false } -> ()
  | Error e -> Alcotest.fail (Client.Error.to_string e)
  | Ok _ -> Alcotest.fail "a response from nobody"

(* {1 TLS} *)

let certificate =
  match Kirin_tls.Certificate.generate [ "localhost"; "127.0.0.1" ] with
  | Ok certificate -> certificate
  | Error e -> failwith (Fmt.to_to_string Kirin_tls.Certificate.pp_error e)

(* It is the last one of the chain. *)
let authority =
  let chain, _ = Kirin_tls.Certificate.current certificate in
  X509.Certificate.encode_pem (List.nth chain (List.length chain - 1))

let hello = "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nhello"

let tls _env socket =
  let shows = Kirin_tls.Certificate.current certificate in
  let config = Result.get_ok (Tls.Config.server ~certificates:(`Single shows) ()) in
  let rec answer flow reader =
    if Eio.Buf_read.line reader = "" then Eio.Flow.copy_string hello flow;
    answer flow reader
  in
  Eio.Net.run_server socket ~on_error:ignore (fun socket _ ->
    match Kirin_tls.Flow.server config socket with
    | Ok tls ->
      let flow = Kirin_tls.Flow.flow tls in
      (try answer flow (Eio.Buf_read.of_flow flow ~max_size:10_000) with End_of_file -> ())
    | Error _ -> ())

let over_tls () =
  with_server tls @@ fun env port ->
  let trust = Result.get_ok (Client.Trust.only authority) in
  with_client env ~trust @@ fun client ->
  List.iter
    (fun host ->
      for _ = 1 to 3 do
        check_outcome host (Ok (200, "hello"))
          (Client.get client (Printf.sprintf "https://%s:%d/" host port))
      done)
    [ "localhost"; "127.0.0.1" ]

let authorities_of_the_system () =
  let variable = "SSL_CERT_FILE" in
  let file = Filename.temp_file "kirin-authority" ".pem" in
  Fun.protect ~finally:(fun () -> Sys.remove file) @@ fun () ->
  Out_channel.with_open_bin file (fun channel -> output_string channel authority);
  with_server tls @@ fun env port ->
  let get ?trust () =
    with_client env ?trust @@ fun client ->
    Client.get client (Printf.sprintf "https://localhost:%d/" port)
  in
  let stranger = Certificates.(authority "Somebody else").pem in
  Unix.putenv variable file;
  check_outcome "they are the default" (Ok (200, "hello")) (get ());
  check_outcome "next to others" (Ok (200, "hello"))
    (get () ~trust:(Result.get_ok (Client.Trust.system_and stranger)));
  let there_are_none name value =
    Unix.putenv variable value;
    match get () with
    | Error { reason = No_authorities _; sent = false } -> ()
    | Error e -> Alcotest.failf "%s: %s" name (Client.Error.to_string e)
    | Ok _ -> Alcotest.failf "%s: a response" name
  in
  there_are_none "a file that is not there" (file ^ ".old");
  there_are_none "a variable without a value" "";
  Out_channel.with_open_bin file (fun channel -> output_string channel "nothing");
  there_are_none "a file without certificates" file

let tests =
  [
    Alcotest.test_case "what Kirin answers" `Quick what_kirin_answers;
    Alcotest.test_case "events" `Quick events;
    Alcotest.test_case "a body that is too long for the server" `Quick too_long_for_the_server;
    Alcotest.test_case "closed while it is idle" `Quick closed_while_idle;
    Alcotest.test_case "several domains" `Quick several_domains;
    Alcotest.test_case "a body in another domain" `Quick a_body_in_another_domain;
    Alcotest.test_case "localhost" `Quick localhost;
    Alcotest.test_case "nobody there" `Quick nobody_there;
    Alcotest.test_case "TLS" `Quick over_tls;
    Alcotest.test_case "the authorities of the system" `Quick authorities_of_the_system;
  ]
