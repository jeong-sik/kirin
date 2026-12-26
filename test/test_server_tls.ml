(* What a server makes of its settings for TLS and HTTP/2, on a clock that needs no
   time. The TLS in here agrees with everybody and encrypts nothing: test/tls has the real
   one, and test_https.ml has a whole program with it. *)

module C = Test_client
module Logger = Kirin.Logger
module M = Kirin.Metrics
module Request = Kirin.Request
module S = Test_served
module Secure = Kirin_http.Secure

let check = Alcotest.check
let strings = Alcotest.(list string)

let config ?tls ?(http2 = Kirin.default_config.http2) ?metrics () =
  { Kirin.default_config with tls; http2; metrics; on_finished = ignore }

let tls = C.agreed None
let hello _ = Kirin.text "hello"

(* What a client gets for one request. *)
let ask ?(headers = []) config app =
  let request = C.request ~headers:(headers @ C.close) "/" in
  match S.responses ~config (fun ~sleep:_ -> app) request with
  | [ response ] -> Test_responses.body response
  | responses -> Alcotest.failf "%d responses" (List.length responses)

(* -- HTTP/2 ----------------------------------------------------------------- *)

let what_it_offers () =
  let offers http2 =
    let offered = ref [] in
    let agree ~protocols flow =
      offered := protocols;
      Ok { Secure.flow; protocol = None }
    in
    check Alcotest.string "a response" "hello"
      (ask (config ~tls:{ tls with agree } ~http2 ()) hello);
    !offered
  in
  check strings "never" [ "http/1.1" ] (offers `Never);
  check strings "with TLS" [ "h2"; "http/1.1" ] (offers `With_tls);
  check strings "always" [ "h2"; "http/1.1" ] (offers `Always)

(* A proxy that was told to use HTTP/2 begins with this (RFC 9113 §3.4). *)
let preface = "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n"

let without_tls () =
  let answers http2 =
    S.with_server ~config:(config ~http2 ()) (fun ~sleep:_ -> hello)
    @@ fun { connect; sleep; _ } ->
    let client = connect () in
    C.send client preface;
    sleep 1.;
    let received = C.received client in
    let is_a_frame_of_settings =
      String.length received >= Kirin_http.Frame.header_size && received.[3] = '\004'
    in
    if String.starts_with received ~prefix:"HTTP/1.1 505 " then "HTTP/1.1"
    else if is_a_frame_of_settings then "HTTP/2"
    else received
  in
  check Alcotest.string "never" "HTTP/1.1" (answers `Never);
  check Alcotest.string "with TLS" "HTTP/1.1" (answers `With_tls);
  check Alcotest.string "always" "HTTP/2" (answers `Always);
  check Alcotest.string "always, for a client of HTTP/1.1" "hello"
    (ask (config ~http2:`Always ()) hello)

(* GET / on the first stream, after settings that change nothing (RFC 7541, Appendix A). *)
let a_get =
  preface ^ "\x00\x00\x00\x04\x00\x00\x00\x00\x00"
  ^ "\x00\x00\x06\x01\x05\x00\x00\x00\x01\x82\x86\x84\x41\x01t"

let what_is_told_about_it () =
  let seen = ref [] in
  let config =
    { (config ~tls:(C.agreed (Some "h2")) ()) with
      on_finished = (fun request -> seen := request :: !seen) }
  in
  S.with_server ~config (fun ~sleep:_ -> hello) (fun { connect; sleep; _ } ->
    let client = connect () in
    C.send client a_get;
    sleep 1.;
    check Alcotest.bool "a response" true
      (Test_responses.contains (C.received client) "hello"));
  match !seen with
  | [ ({ status = Some `OK; ending = Whole; _ } as request) ] ->
    check Alcotest.string "the protocol" {|"HTTP/2"|}
      (Yojson.Safe.to_string (List.assoc "protocol" (Kirin.Finished.fields request)))
  | requests ->
    Alcotest.failf "it is not over: %s"
      (String.concat ", " (List.map Kirin.Finished.to_string requests))

(* -- Requests --------------------------------------------------------------- *)

let scheme () =
  let app req =
    Kirin.text
      (match Request.scheme req with
       | Some `Https -> "https"
       | Some `Http -> "http"
       | None -> "nobody has said it")
  in
  let check name expected ?tls ?says app =
    let headers = Option.fold says ~none:[] ~some:(fun it -> [ "X-Forwarded-Proto", it ]) in
    check Alcotest.string name expected (ask ~headers (config ?tls ()) app)
  in
  check "with TLS" "https" ~tls app;
  check "without" "nobody has said it" app;
  check "a client that says something else" "https" ~tls ~says:"http" app;
  let app = Kirin.behind_proxies [ "127.0.0.1" ] app in
  check "a proxy without TLS that has it on the outside" "https" ~says:"https" app;
  check "a proxy with TLS that has none on the outside" "http" ~tls ~says:"http" app;
  check "a proxy with TLS that says nothing" "nobody has said it" ~tls app

(* -- Connections ------------------------------------------------------------ *)

let kinds = [ "not_tls"; "connection_lost"; "timeout"; "refused" ]

let failures () =
  let see failure ~kind ~why =
    let metrics = M.create () in
    let check_counts name expected =
      check Alcotest.(list (option (float 0.))) (why ^ ": " ^ name)
        (List.map (fun kind -> Some (expected kind)) kinds)
        (List.map
           (fun kind ->
             S.number metrics "kirin_tls_failures_total" ~labels:[ "error_type", kind ])
           kinds)
    in
    let config = config ~tls:(C.secure (fun _ -> Error failure)) ~metrics () in
    let entries =
      S.entries_of @@ fun () ->
      S.with_server ~config (fun ~sleep:_ -> hello) @@ fun { connect; _ } ->
      check_counts "from the beginning" (fun _ -> 0.);
      let client = connect () in
      C.leave client;
      ignore (C.await_closed client : float)
    in
    check_counts "afterwards" (fun other -> if other = kind then 1. else 0.);
    check strings "the log" [ "No TLS with 127.0.0.1: " ^ why ]
      (List.map (fun { Logger.message; _ } -> message) entries);
    check Alcotest.bool "without any setting" true
      (List.for_all (fun { Logger.level; _ } -> level = Logger.Info) entries)
  in
  see Not_secure ~kind:"not_tls" ~why:"the client does not speak TLS";
  see Ended ~kind:"connection_lost" ~why:"the client left during the handshake";
  see Too_slow ~kind:"timeout" ~why:"the handshake took too long";
  see (Refused "no cipher") ~kind:"refused" ~why:"no cipher"

(* -- The certificate -------------------------------------------------------- *)

(* What the log says while a server runs for [seconds] with this [watch]. One request is
   served at the end. *)
let watched ~seconds watch =
  let entries =
    S.entries_of @@ fun () ->
    S.with_server ~config:(config ~tls:{ tls with watch } ()) (fun ~sleep:_ -> hello)
    @@ fun { connect; sleep; _ } ->
    sleep seconds;
    let client = connect () in
    C.send client (C.request ~headers:C.close "/");
    ignore (C.await_closed client : float);
    check Alcotest.bool "a response" true
      (String.ends_with (C.received client) ~suffix:"\r\n\r\nhello")
  in
  List.map
    (fun { Logger.level; message; backtrace; _ } ->
      check Alcotest.bool "an error" true (level = Logger.Error);
      message, Option.is_some backtrace)
    entries

let entries = Alcotest.(list (pair string bool))

let as_long_as_the_server () =
  let looks = ref 0 and is_looking = ref false in
  let watch ~clock:_ ~on_problem =
    incr looks;
    is_looking := true;
    on_problem "the certificate is over";
    Fun.protect Eio.Fiber.await_cancel ~finally:(fun () -> is_looking := false)
  in
  check entries "the log hears of problems" [ "TLS: the certificate is over", false ]
    (watched watch ~seconds:1000.);
  check Alcotest.(pair int bool) "one that ends with the server" (1, false) (!looks, !is_looking)

let nothing_to_look_after () =
  let looks = ref 0 in
  check entries "nothing to say" []
    (watched ~seconds:1000. (fun ~clock:_ ~on_problem:_ -> incr looks));
  check Alcotest.int "it is done" 1 !looks

(* It is no reason to end a server that its certificate cannot be renewed. *)
let a_defect () =
  let looks = ref [] in
  let watch ~clock ~on_problem:_ =
    looks := Eio.Time.now clock :: !looks;
    failwith "a defect"
  in
  let line = {|Nobody looks after the certificate for a minute: Failure("a defect")|} in
  check entries "each time" [ line, true; line, true ] (watched watch ~seconds:100.);
  check Alcotest.(list (float 0.)) "once a minute" [ 0.; 60. ] (List.rev !looks)

let () =
  let test name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "A server with TLS"
    [
      ( "HTTP/2",
        [
          test "what it offers" what_it_offers;
          test "without TLS" without_tls;
          test "what is told about it" what_is_told_about_it;
        ] );
      ("requests", [ test "the scheme" scheme ]);
      ("connections", [ test "failures" failures ]);
      ( "the certificate",
        [
          test "as long as the server" as_long_as_the_server;
          test "nothing to look after" nothing_to_look_after;
          test "a defect" a_defect;
        ] );
    ]
