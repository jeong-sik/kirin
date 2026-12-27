(* TLS: whom the client talks to, and how a connection with it ends. *)

open Scripted_server
module Tls_flow = Kirin_tls.Flow

let url = "https://server.test/"
let today = Certificates.today
let trust pem = Result.get_ok (Client.Trust.only pem)
let trusted = trust Certificates.trusted.pem

(* [script] on the inside of TLS. [on_end] gets the connection when the client has left. *)
let with_tls ?version ?ciphers ?(shows = Certificates.certificate) ?(on_end = ignore) script c =
  let chain, key = shows in
  let config =
    Certificates.get
      (Tls.Config.server ?version ?ciphers ~certificates:(`Single ([ chain ], key))
         ~alpn_protocols:[ "h2"; "http/1.1" ] ())
  in
  match Tls_flow.server config c.flow with
  | Error _ -> ()
  | Ok tls ->
    let flow = Tls_flow.flow tls in
    Fun.protect
      (fun () -> script { c with flow; reader = Eio.Buf_read.of_flow flow ~max_size:max_int })
      ~finally:(fun () -> on_end tls)

let run ?names ?limits ?(trust = trusted) ?(today = today) script fn =
  run ?names ?limits ~trust ~today script fn

let both_versions = [ "TLS 1.3", (`TLS_1_3, `TLS_1_3); "TLS 1.2", (`TLS_1_2, `TLS_1_2) ]

let versions () =
  List.iter
    (fun (name, version) ->
      let seen = ref None in
      let script = with_tls ~version ~on_end:(fun tls -> seen := Some tls) (always hello) in
      run script @@ fun client server ->
      check_hello name (Client.get client url);
      check_hello name (Client.get client url);
      check_int name 1 (count server);
      check_seconds name 30. (await_closed (first_connection server));
      settle ();
      let seen = Option.get !seen in
      Alcotest.(check bool) (name ^ ": the client says goodbye") true
        (Tls_flow.ending seen = Some `Goodbye);
      Alcotest.(check (option string)) (name ^ ": the only protocol of the client") (Some "http/1.1")
        (Tls_flow.protocol seen))
    both_versions

(* Whether the client talks to a server that shows [shows]. If it does not, the server
   gets nothing of the request, and nobody asks it a second time. *)
let accepts ?trust ?today ?version ?(host = "server.test") shows =
  let requests = ref 0 in
  let script =
    with_tls ?version ~shows
      (serve (fun c _ ->
         incr requests;
         send c hello))
  in
  let names = [ host, [ "192.0.2.1" ] ] in
  run ?trust ?today ~names script @@ fun client server ->
  match Client.get client ("https://" ^ host ^ "/") ~retries:2 with
  | Ok _ -> true
  | Error { reason = Untrusted _; sent = false } ->
    settle ();
    check_int "connections" 1 (count server);
    check_int "requests" 0 !requests;
    check_int "open connections" 0 (count_open server);
    false
  | Error e -> Alcotest.fail (Client.Error.to_string e)

let check_accepted name expected accepted = Alcotest.(check bool) name expected accepted

let for_whom () =
  let by = Certificates.trusted in
  let certificate = Certificates.certificate in
  List.iter
    (fun (protocol, version) ->
      let check name expected ?host shows =
        check_accepted (protocol ^ ": " ^ name) expected (accepts ~version ?host shows)
      in
      check "the right name" true certificate;
      check "another name" false (Certificates.server_for "other.test" ~by);
      check "a name below" false (Certificates.server_for "www.server.test" ~by);
      check "all names below" true ~host:"www.server.test"
        (Certificates.server_for "*.server.test" ~by);
      let for_address = Certificates.server_for "192.0.2.1" ~by in
      check "the address" true for_address ~host:"192.0.2.1";
      check "another address" false (Certificates.server_for "192.0.2.2" ~by) ~host:"192.0.2.1";
      check "a name, at an address" false certificate ~host:"192.0.2.1";
      check "the address, at a name" false for_address)
    both_versions

(* The certificate is for the same name. *)
let how_a_name_is_written () =
  List.iter
    (fun (url, name) ->
      run ~names:[ name, [ "192.0.2.1" ] ] (with_tls (always hello)) @@ fun client _ ->
      check_hello url (Client.get client url))
    [ "https://SERVER.Test/", "server.test"; "https://server.test./", "server.test." ]

let when_and_by_whom () =
  let certificate = Certificates.certificate in
  let two_days = 2. *. Certificates.a_day in
  check_accepted "now" true (accepts certificate);
  check_accepted "after its time" false (accepts certificate ~today:(today +. two_days));
  check_accepted "before its time" false (accepts certificate ~today:(today -. two_days));
  let stranger = Certificates.authority "Test authority" in
  let of_a_stranger = Certificates.server_for "server.test" ~by:stranger in
  check_accepted "by an unknown authority" false (accepts of_a_stranger);
  check_accepted "by one that is known here" true
    (accepts of_a_stranger ~trust:(trust stranger.pem));
  check_accepted "by one of several" true
    (accepts certificate ~trust:(trust (stranger.pem ^ Certificates.trusted.pem)))

let authorities () =
  let refuses name pem =
    match Client.Trust.only pem, Client.Trust.system_and pem with
    | Error _, Error _ -> ()
    | _ -> Alcotest.failf "%s: it is taken for an authority" name
  in
  let certificate, key = Certificates.certificate in
  let certificate = X509.Certificate.encode_pem certificate in
  let says_nothing =
    let extensions = X509.Extension.(singleton Key_usage (true, [ `Key_cert_sign ])) in
    Certificates.(sign "Who knows" key ~by:trusted.signs ~extensions)
  in
  refuses "nothing" "";
  refuses "no PEM" "/etc/ssl/ca.pem";
  refuses "the certificate of a server" certificate;
  refuses "one that does not say what it is" (X509.Certificate.encode_pem says_nothing);
  refuses "one among authorities" (Certificates.trusted.pem ^ certificate);
  refuses "a key" (X509.Private_key.encode_pem key)

(* {1 No TLS} *)

let no_tls () =
  let check name script ~tries expected =
    run script @@ fun client server ->
    match Client.get client url ~retries:1 with
    | Error { reason = No_tls reason; sent = false } ->
      Alcotest.(check bool) name true (expected reason);
      settle ();
      check_int (name ^ ": connections") tries (count server);
      check_int (name ^ ": open connections") 0 (count_open server)
    | Error e -> Alcotest.failf "%s: %s" name (Client.Error.to_string e)
    | Ok _ -> Alcotest.failf "%s: a response" name
  in
  check "HTTP"
    (fun c -> send c (response ~status:"400 Bad Request" ""))
    ~tries:1
    (function Tls_flow.Not_tls -> true | Ended | Failed _ -> false);
  check "it leaves" finish ~tries:2
    (function Tls_flow.Ended -> true | Not_tls | Failed _ -> false);
  check "only an old version"
    (with_tls (always hello)
       ~version:(`TLS_1_0, `TLS_1_1)
       ~ciphers:[ `ECDHE_ECDSA_WITH_AES_128_CBC_SHA; `ECDHE_RSA_WITH_AES_128_CBC_SHA ])
    ~tries:1
    (function Tls_flow.Failed _ -> true | Not_tls | Ended -> false);
  (* The TLS library would offer CCM, and [Kirin_tls.Algorithms] does not. The other cipher
     is of TLS 1.2, which this server does not speak: the library wants one that fits to the
     key of the certificate. *)
  check "only another cipher"
    (with_tls (always hello)
       ~version:(`TLS_1_3, `TLS_1_3)
       ~ciphers:[ `AES_128_CCM_SHA256; `ECDHE_ECDSA_WITH_AES_128_GCM_SHA256 ])
    ~tries:1
    (function Tls_flow.Failed _ -> true | Not_tls | Ended -> false);
  run reset (fun client _ ->
    match Client.get client url with
    | Error { reason = Cannot_connect _; sent = false } -> ()
    | Error e -> Alcotest.fail (Client.Error.to_string e)
    | Ok _ -> Alcotest.fail "a response");
  run ignore (fun client server ->
    check_outcome "silence" (failed ~sent:false (Timed_out Connect)) (Client.get client url);
    check_limit "silence" 10. (server.now ()))

(* {1 While both sides agree} *)

(* The server takes a second before it answers. *)
let slow_to_agree (c : connection) =
  c.sleep 1.;
  with_tls (always hello) c

let cancelled_while_they_agree () =
  run slow_to_agree @@ fun client server ->
  Eio.Fiber.first
    (fun () -> ignore (Client.get client url))
    (fun () -> server.sleep 0.5);
  settle ();
  check_int "nothing is left open" 0 (count_open server);
  check_hello "the next request" (Client.get client url)

let client_ends_while_they_agree () =
  run slow_to_agree @@ fun _ server ->
  check_outcome "the request" (failed ~sent:false Client_closed)
    (when_the_client_ends server ~after:0.5 (fun client -> Client.get client url));
  check_seconds "nobody waits" 0.5 (server.now ());
  check_int "nothing is left open" 0 (count_open server)

(* {1 The end of a connection} *)

(* Without a length only the goodbye says that this was all: the connection below TLS can
   be ended by anybody on the way. *)
let cut_or_closed () =
  let text = "HTTP/1.1 200 OK\r\n\r\nhello" in
  let goodbye c = Eio.Flow.shutdown c.flow `Send in
  let script ending =
    with_tls (fun c ->
      ignore (read_request c);
      send c text;
      ending c)
  in
  run (script goodbye) (fun client _ -> check_hello "with a goodbye" (Client.get client url));
  run (script finish) (fun client _ ->
    check_outcome "without one" (failed Connection_lost) (Client.get client url));
  let with_length =
    with_tls (fun c ->
      ignore (read_request c);
      send c hello;
      finish c)
  in
  run with_length (fun client _ -> check_hello "with a length" (Client.get client url))

(* A goodbye after half a request would say that this was all of it. The server has room
   for one later, so it would arrive. *)
let no_goodbye_in_a_request () =
  let ending = ref None in
  let answer_early =
    with_tls ~on_end:(fun tls -> ending := Tls_flow.ending tls) (fun c ->
      ignore (Eio.Buf_read.line c.reader : string);
      respond c ~status:"413 Too Large" "no";
      c.sleep 0.5;
      ignore (Eio.Buf_read.take_all c.reader : string))
  in
  let script c =
    take_only c 10_000;
    answer_early c
  in
  run script @@ fun client server ->
  let body = { Client.content_type = "a/b"; bytes = String.make 1_000_000 'x' } in
  check_outcome "the answer" (Ok (413, "no")) (Client.post client url ~body);
  check_seconds "nobody waits" 0. (await_closed (first_connection server));
  server.sleep 1.;
  Alcotest.(check bool) "there is no goodbye" true (!ending = Some `Cut)

let long_bodies () =
  let bytes = String.init 1_000_000 (fun i -> Char.chr (i * 7 mod 256)) in
  let echo = with_tls (serve (fun c request -> respond c request.body)) in
  run echo @@ fun client _ ->
  match Client.post client url ~body:{ content_type = "a/b"; bytes } with
  | Error e -> Alcotest.fail (Client.Error.to_string e)
  | Ok response -> Alcotest.(check bool) "it comes back" true (response.body = bytes)

(* {1 From one scheme to the other} *)

let redirects () =
  let answer = serve (fun c request -> respond c request.line) in
  let away location = serve (fun c _ -> respond c ~status:"302 F" ~headers:[ "Location", location ] "away") in
  let plain = "http://server.test/" in
  run (in_turn [ away url; with_tls answer ]) (fun client _ ->
    check_outcome "from http to https" (Ok (200, "GET / HTTP/1.1")) (Client.get client plain ~redirects:1));
  run (in_turn [ with_tls (away plain); answer ]) (fun client server ->
    check_outcome "not from https to http" (Ok (302, "away")) (Client.get client url ~redirects:1);
    check_int "one connection" 1 (count server))

let ports () =
  run (in_turn [ with_tls (always hello); always hello ]) @@ fun client server ->
  check_hello "https" (Client.get client url);
  check_hello "http on the same port" (Client.get client "http://server.test:443/");
  Alcotest.(check (list int)) "two connections" [ 443; 443 ]
    (List.map (fun (_, _, port) -> port) server.attempts)

let tests =
  [
    Alcotest.test_case "versions" `Quick versions;
    Alcotest.test_case "for whom a certificate is" `Quick for_whom;
    Alcotest.test_case "how a name is written" `Quick how_a_name_is_written;
    Alcotest.test_case "when and by whom it is signed" `Quick when_and_by_whom;
    Alcotest.test_case "authorities" `Quick authorities;
    Alcotest.test_case "no TLS" `Quick no_tls;
    Alcotest.test_case "cancelled while both sides agree" `Quick cancelled_while_they_agree;
    Alcotest.test_case "the client ends while both sides agree" `Quick
      client_ends_while_they_agree;
    Alcotest.test_case "cut or closed" `Quick cut_or_closed;
    Alcotest.test_case "no goodbye inside of a request" `Quick no_goodbye_in_a_request;
    Alcotest.test_case "long bodies" `Quick long_bodies;
    Alcotest.test_case "redirects" `Quick redirects;
    Alcotest.test_case "ports" `Quick ports;
  ]
