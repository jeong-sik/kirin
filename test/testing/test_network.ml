(* Servers and clients on the network of a test. *)

module T = Kirin_testing
module Client = Kirin_client
module Tls_flow = Kirin_tls.Flow

let home = "http://localhost"
let hello _req = Kirin.text "hello"
let page (response : string Client.response) = Http.Status.to_int response.status, response.body

let check_page name expected response =
  Alcotest.(check (pair int string)) name expected (page response)

let get ?headers client url = T.ok (Client.get client url ?headers)

(* What the user gets, and not what the handler returns. *)
let real_http () =
  T.run @@ fun t ->
  let long = String.concat " " (List.init 1000 string_of_int) in
  let handler = Kirin.router [ Kirin.get "/" (fun _ -> Kirin.text long) ] in
  T.serve t home (Kirin.compress handler);
  let client = T.client t in
  let response = get client home ~headers:[ "Accept-Encoding", "gzip" ] in
  Alcotest.(check (option string)) "compressed" (Some "gzip")
    (Http.Header.get response.headers "content-encoding");
  Alcotest.(check bool) "so it is shorter" true
    (String.length response.body < String.length long);
  let head = T.ok (Client.request client `HEAD home) in
  check_page "HEAD has no body" (200, "") head;
  Alcotest.(check (option string)) "but its length" (Some (string_of_int (String.length long)))
    (Http.Header.get head.headers "content-length");
  check_page "a path that is not there" (404, "") { (get client (home ^ "/x")) with body = "" }

let several () =
  T.run @@ fun t ->
  let says text _req = Kirin.text text in
  T.serve t home (says "home");
  T.serve t "http://localhost:8000" (says "another port");
  T.serve t "http://admin.localhost" (says "a name below it");
  T.serve t "http://shop.example" (says "another host");
  T.serve t "http://10.0.0.7:81" (says "an address");
  T.serve t "http://[2001:db8::1]" (says "a longer address");
  let client = T.client t in
  List.iter
    (fun (url, text) -> check_page url (200, text) (get client url))
    [
      home, "home";
      "http://localhost:80/", "home";
      "http://localhost:8000", "another port";
      "http://admin.localhost", "a name below it";
      "http://shop.example/a?b", "another host";
      "http://10.0.0.7:81", "an address";
      "http://[2001:db8::1]", "a longer address";
    ]

let error result =
  match result with
  | Ok response -> Alcotest.failf "there was a response: %d" (fst (page response))
  | Error { Client.Error.reason; _ } -> reason

let nobody () =
  T.run @@ fun t ->
  T.serve t home hello;
  let client = T.client t in
  let nowhere = Client.get client "http://kirin.example" in
  (match nowhere with
   | Error ({ reason = Unknown_host; _ } as error) ->
     let failure = Failure (Client.Error.to_string error) in
     Alcotest.check_raises "ok says why" failure (fun () -> ignore (T.ok nowhere))
   | Error _ | Ok _ -> Alcotest.fail "a name that nobody has");
  (match Eio.Net.getaddrinfo (T.env t)#net "localhost" with
   | _ -> Alcotest.fail "the network of the system"
   | exception Failure _ -> ());
  match error (Client.get client "http://localhost:81") with
  | Cannot_connect (Eio.Io (Eio.Net.E (Connection_failure (Refused _)), _)) -> ()
  | _ -> Alcotest.fail "a port on which nobody listens"

let refused name why fn =
  match fn () with
  | () -> Alcotest.failf "%s: nothing was wrong" name
  | exception Invalid_argument text -> Alcotest.(check string) name why text

let wrong_calls () =
  T.run @@ fun t ->
  T.serve t home hello;
  refused "twice" "Kirin_testing: somebody is at http://localhost already" (fun () ->
    T.serve t home hello);
  refused "twice at one address" "Kirin_testing: somebody is at http://a.example already"
    (fun () -> T.serve t "http://a.example" ~address:"127.0.0.1" hello);
  refused "by hand" "Kirin_testing: somebody is at http://localhost already" (fun () ->
    T.serve_by_hand t home ignore);
  let example = "http://localhost or https://shop.example:8000" in
  List.iter
    (fun text ->
      refused text
        (Printf.sprintf "Kirin_testing: %S should look like %s" text example)
        (fun () -> T.serve t text hello))
    [ ""; "localhost"; "http://localhost/path"; "http://localhost?a"; "ws://localhost" ];
  refused "an address of an address" "Kirin_testing: ~address is for a name" (fun () ->
    T.serve t "http://10.0.0.1" ~address:"10.0.0.2" hello);
  refused "to stop nobody"
    "Kirin_testing.stop: nobody is at \"http://b.example\", or it was told to stop already"
    (fun () -> T.stop t "http://b.example")

(* An application that asks other servers, and itself. *)
let applications_ask () =
  T.run @@ fun t ->
  let ask client url _req = Kirin.text ("they say " ^ (get client url).body) in
  let client = T.client t in
  T.serve t "http://weather.example" (fun _ -> Kirin.text "sun");
  T.serve t home
    (Kirin.router
       [
         Kirin.get "/weather" (ask client "http://weather.example");
         Kirin.get "/twice" (ask client (home ^ "/weather"));
       ]);
  check_page "through two servers" (200, "they say they say sun") (get client (home ^ "/twice"))

(* {1 Addresses} *)

let addresses () =
  T.run @@ fun t ->
  T.serve t home hello;
  T.serve t "http://app.localhost" hello;
  T.serve t "http://shop.example" hello;
  T.serve t "http://intranet.example" ~address:"10.0.0.5" hello;
  T.serve_by_hand t "http://printer.example" ~address:"10.0.0.6" ignore;
  let client =
    Client.create ~sw:(T.switch t) ~env:(T.env t) ~network:(T.network t)
      ~allow:Client.Address.is_public ()
  in
  check_page "others are public" (200, "hello") (get client "http://shop.example");
  List.iter
    (fun url ->
      match error (Client.get client url) with
      | Forbidden_address -> ()
      | _ -> Alcotest.failf "%s is no public address" url)
    [ home; "http://app.localhost"; "http://intranet.example"; "http://printer.example" ];
  T.stop t "http://intranet.example";
  T.serve t "http://intranet.example" ~address:"50.1.2.3" hello;
  check_page "the last address counts" (200, "hello") (get client "http://intranet.example");
  T.serve t "http://intranet.example:81" ~address:"50.1.2.4" hello;
  (* One that has no connection yet. *)
  let client = T.client t in
  (match error (Client.get client "http://intranet.example") with
   | Cannot_connect _ -> ()
   | reason -> Alcotest.fail (Client.Error.to_string { reason; sent = false }));
  check_page "the first server has only its address" (200, "hello")
    (get client "http://50.1.2.3")

let senders () =
  T.run @@ fun t ->
  let who req =
    Kirin.text (Option.fold (Kirin.Request.client req) ~none:"-" ~some:Kirin.Ip.to_string)
  in
  T.serve t home (Kirin.Proxies.trust [ "192.0.2.1" ] who);
  let ask t = (get (T.client t) home ~headers:[ "X-Forwarded-For", "203.0.113.7" ]).body in
  Alcotest.(check string) "at first" "127.0.0.1" (ask t);
  Alcotest.(check string) "from elsewhere" "198.51.100.1" (ask (T.from "198.51.100.1" t));
  Alcotest.(check string) "a proxy that is trusted" "203.0.113.7" (ask (T.from "192.0.2.1" t));
  match T.from "nowhere" t with
  | _ -> Alcotest.fail "this is no address"
  | exception Invalid_argument _ -> ()

(* {1 HTTPS} *)

let https () =
  let another_authority = T.run T.trust in
  T.run @@ fun t ->
  let client = T.client t in
  let scheme req =
    match Kirin.Request.scheme req with
    | Some `Https -> Kirin.text "https"
    | Some `Http | None -> Kirin.text "something else"
  in
  let bank = "https://bank.example" in
  T.serve t bank scheme;
  T.serve t "https://10.0.0.1:8443" scheme;
  T.serve t "http://bank.example" hello;
  check_page "a client that was there before" (200, "https") (get client bank);
  check_page "an address" (200, "https") (get client "https://10.0.0.1:8443");
  check_page "the same host without TLS" (200, "hello") (get client "http://bank.example");
  let distrustful =
    Client.create ~sw:(T.switch t) ~env:(T.env t) ~network:(T.network t)
      ~trust:another_authority ()
  in
  (match error (Client.get distrustful bank) with
   | Untrusted _ -> ()
   | reason -> Alcotest.fail (Client.Error.to_string { reason; sent = false }));
  let c = T.Connection.connect t bank in
  T.Connection.send c "GET / HTTP/1.1\r\nHost: bank.example\r\n\r\n";
  ignore (T.Connection.await_closed c : float);
  Alcotest.(check bool) "somebody without TLS" true
    (String.starts_with ~prefix:"HTTP/1.1 400 " (T.Connection.received c));
  check_page "and the server goes on" (200, "https") (get client bank)

(* The clients of the network speak HTTP/1.1. This one can only do HTTP/2, whose server
   begins with SETTINGS (RFC 9113 §3.4). *)
let http2 () =
  T.run @@ fun t ->
  T.serve t "https://bank.example" hello;
  let trust_everybody ?ip:_ ~host:_ _ = Ok None in
  let config =
    Result.get_ok
      (Tls.Config.client ~authenticator:trust_everybody ~alpn_protocols:[ "h2" ] ())
  in
  match Tls_flow.client config T.Connection.(flow (connect t "https://bank.example")) with
  | Error error -> Alcotest.failf "%a" Tls_flow.pp_error error
  | Ok tls ->
    Alcotest.(check (option string)) "both agree" (Some "h2") (Tls_flow.protocol tls);
    let header = Cstruct.create Kirin_http.Frame.header_size in
    Eio.Flow.read_exact (Tls_flow.flow tls) header;
    Alcotest.(check int) "SETTINGS" 4 (Cstruct.get_uint8 header 3)

(* {1 The server's side} *)

let configs () =
  let finished = ref 0 in
  let short = { Kirin_http.Limits.default with body_size = 3 } in
  let config =
    {
      Kirin.Server.default_config with
      limits = short;
      on_finished = (fun _ -> incr finished);
    }
  in
  T.run (fun t ->
    T.serve t home ~config (fun req -> Kirin.text (Kirin.body req));
    let post bytes =
      T.ok (Client.post (T.client t) home ~body:{ content_type = "text/plain"; bytes })
    in
    check_page "a body that fits" (200, "abc") (post "abc");
    Alcotest.(check int) "and one that does not" 413 (fst (page (post "abcd")));
    T.sleep t 0.;
    Alcotest.(check int) "both were counted" 2 !finished)

(* With these, [Kirin.run] does not start. *)
let impossible_configs () =
  let default = Kirin.Server.default_config in
  T.run @@ fun t ->
  List.iter
    (fun (name, config) ->
      match T.serve t home hello ~config with
      | () -> Alcotest.failf "a server with %s" name
      | exception Invalid_argument _ -> ())
    [
      "-1 connections", { default with max_connections = -1 };
      "no requests", { default with max_requests = 0 };
      "no room for responses", { default with max_unsent = 0 };
      "no domain", { default with domains = 0 };
      "a port that is none", { default with port = 65_536 };
      "no room for new clients", { default with backlog = 0 };
      "less notice than none", { default with notice = -1. };
      "a grace that is no number", { default with grace = nan };
      "no time to clean up", { default with cleanup = 0. };
    ];
  T.serve t home hello;
  check_page "and the place is still free" (200, "hello") (get (T.client t) home)

exception Broken

let the_log () =
  T.run @@ fun t ->
  T.serve t home (fun req -> if Kirin.Request.path req = "/" then hello req else raise Broken);
  let client = T.client t in
  let entries =
    Test_served.entries_of ~min_level:Info (fun () ->
      check_page "a request" (200, "hello") (get client home);
      Alcotest.(check int) "one that fails" 500 (fst (page (get client (home ^ "/broken"))));
      T.sleep t 1.)
  in
  match entries with
  | [ { level = Error; message; _ } ] ->
    Alcotest.(check bool) message true
      (String.ends_with message ~suffix:(Printexc.to_string Broken))
  | _ -> Alcotest.failf "%d entries" (List.length entries)

let tests =
  [
    "real HTTP", `Quick, real_http;
    "several servers", `Quick, several;
    "nobody is there", `Quick, nobody;
    "wrong calls", `Quick, wrong_calls;
    "applications that ask", `Quick, applications_ask;
    "addresses of servers", `Quick, addresses;
    "addresses of clients", `Quick, senders;
    "https", `Quick, https;
    "HTTP/2", `Quick, http2;
    "configurations", `Quick, configs;
    "impossible configurations", `Quick, impossible_configs;
    "the log", `Quick, the_log;
  ]
