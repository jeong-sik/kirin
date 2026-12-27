(* What a server makes of {!Kirin_tls.server}: HTTP inside of TLS. *)

module Application = Kirin_http.Application
module C = Kirin_testing.Connection
module Certificate = Kirin_tls.Certificate
module Connection = Kirin_http.Connection
module Flow = Kirin_tls.Flow
module Limits = Kirin_http.Limits
module Response = Kirin_http.Response
module Secure = Kirin_http.Secure
module T = Kirin_testing

let host = "localhost"
let certificate = Test_certificate.loaded (Certificate.generate [ host ])
let authority = List.nth (fst (Certificate.current certificate)) 1
let ok : Response.body = String "ok"

(* [fn connect], where each [connect ()] is the client's end of one more connection, and
   what the server says about it in the end. *)
let with_server ?(http2 = true) ?(body = ok) ?(on_finished = fun _ _ -> ()) fn () =
  T.run @@ fun t ->
  let sw = T.switch t in
  let response = { Response.status = `OK; headers = Http.Header.init (); body } in
  let application =
    {
      Application.respond = (fun _ -> response);
      on_failure = (fun _ _ -> response);
      amend = Fun.id;
      report = (fun _ _ -> ());
      on_finished;
    }
  in
  let shared =
    let clock = (T.env t)#clock and mono_clock = (T.env t)#mono_clock in
    let leaving, _ = Eio.Promise.create () in
    let load = Kirin_http.Load.create ~requests:max_int ~unsent:max_int in
    Connection.share ~sw ~limits:Limits.default ~load ~leaving ~clock ~mono_clock
      ~secure:(Kirin_tls.server certificate) ~http2 (fun ~peer:_ serve -> serve application)
  in
  let connect () =
    let c, flow = C.pair t in
    let served =
      Eio.Fiber.fork_promise ~sw (fun () ->
        let result = Connection.serve shared ~peer:(`Unix "") ~reset:ignore flow in
        Eio.Resource.close flow;
        match result with
        | Ok () -> "served"
        | Error failure -> Fmt.to_to_string Secure.pp_failure failure)
    in
    c, fun () -> Eio.Promise.await_exn served
  in
  fn connect

let client ?alpn_protocols ?(trusts = [ authority ]) c =
  Flow.client (Credentials.client ?alpn_protocols ~trusts ~wants:host ()) (C.flow c)

let request version =
  Fmt.str "GET / HTTP/%s\r\nHost: %s\r\nConnection: close\r\n\r\n" version host

(* Everything that the server says, and how it ends. *)
let ask tls version =
  let flow = Flow.flow tls in
  Eio.Flow.copy_string (request version) flow;
  let text = Eio.Flow.read_all flow in
  let ending =
    match Flow.ending tls with
    | Some `Goodbye -> "a goodbye"
    | Some `Cut -> "cut"
    | None -> "open"
  in
  Alcotest.(check bool) "a response" true
    (String.starts_with text ~prefix:"HTTP/1.1 200 OK\r\n");
  Alcotest.(check bool) "and what it says" true (String.ends_with text ~suffix:"\r\n\r\nok");
  ending

let a_request connect =
  let c, result = connect () in
  let tls = Test_flow.agreed (client c) in
  Alcotest.(check string) "the client knows that it was all" "a goodbye" (ask tls "1.1");
  Alcotest.(check string) "the server is content" "served" (result ())

(* With HTTP/1.0 the end of the connection is the end of the body. *)
let cut_body : Response.body =
  Stream { length = None; write = (fun { send; _ } -> send "ok"; failwith "a defect") }

let a_response_that_is_cut connect =
  let c, _ = connect () in
  let tls = Test_flow.agreed (client c) in
  Alcotest.(check string) "the client knows that something is missing" "cut" (ask tls "1.0")

(* It reads the beginning of the response, and then nothing. *)
let a_client_that_takes_nothing () =
  let seen = ref [] in
  let on_finished _ finished = seen := finished :: !seen in
  let ask connect =
    let c, result = connect () in
    let tls = Test_flow.agreed (client c) in
    C.take_only c 1000;
    Eio.Flow.copy_string (request "1.1") (Flow.flow tls);
    Alcotest.(check string) "the server is done with it" "served" (result ())
  in
  with_server ~body:(String (String.make 3000 'x')) ~on_finished ask ();
  match !seen with
  | [ { Application.ending = Stalled; seconds; _ } ] ->
    Alcotest.(check (float 1.)) "after the time for a write" Limits.default.write seconds
  | _ -> Alcotest.fail "nobody says that the client has stalled"

(* The protocol that the client takes to be chosen, and the kind of the first frame, if this
   is HTTP/2 (RFC 9113 §3.4). *)
let chosen connect protocols =
  let c, result = connect () in
  let outcome =
    match client ~alpn_protocols:protocols c with
    | Error _ as refused -> Test_flow.outcome refused
    | Ok tls -> (
      match Flow.protocol tls with
      | Some "h2" ->
        let header = Test_flow.read (Flow.flow tls) Kirin_http.Frame.header_size in
        Fmt.str "h2, frame %d" (Char.code header.[3])
      | Some protocol -> protocol
      | None -> "none")
  in
  C.leave c;
  outcome ^ "; " ^ result ()

let protocols connect =
  let check name protocols expected =
    Alcotest.(check string) name expected (chosen connect protocols)
  in
  check "a browser" [ "h2"; "http/1.1" ] "h2, frame 4; served";
  check "a client without HTTP/2" [ "http/1.1" ] "http/1.1; served";
  check "a client that speaks something else" [ "irc" ]
    "told: no application protocol; no application protocol"

let without_http2 connect =
  Alcotest.(check string) "a browser" "http/1.1; served" (chosen connect [ "h2"; "http/1.1" ])

let failures connect =
  let c, result = connect () in
  Alcotest.(check string) "a client that does not trust the server" "refused: bad certificate"
    (Test_flow.outcome (client ~trusts:[] c));
  Alcotest.(check string) "the server knows who has refused" {|the client says "bad certificate"|}
    (result ());
  let c, result = connect () in
  C.send c (request "1.1");
  let text = Eio.Flow.read_all (C.flow c) in
  Alcotest.(check bool) "HTTP without TLS is told so" true
    (String.starts_with text ~prefix:"HTTP/1.1 400 Bad Request\r\n");
  C.leave c;
  Alcotest.(check string) "so is the server" "the client does not speak TLS" (result ())

(* [hello] with the extension that says that early data follows. *)
let announcing_early_data hello =
  let extension = "\x00\x2a\x00\x00" in
  let after at = at + 1 + Char.code hello.[at] in
  let session_id = 43 in
  let ciphers = after session_id in
  let compression = ciphers + 2 + String.get_uint16_be hello ciphers in
  let extensions = after compression in
  let bytes = Bytes.of_string (hello ^ extension) in
  let grow at =
    Bytes.set_uint16_be bytes at (String.get_uint16_be hello at + String.length extension)
  in
  let record = 3 and message = 7 in
  List.iter grow [ record; message; extensions ];
  Bytes.to_string bytes

(* Another server under the same name has allowed its clients to send a request right behind
   the hello. *)
let early_data connect =
  let _, hello = Tls.Engine.client (Credentials.client ~trusts:[ authority ] ~wants:host ()) in
  let record = "\x17\x03\x03\x40\x00" ^ String.make 0x4000 'x' in
  let check name hello ~records expected =
    let c, result = connect () in
    C.send c hello;
    for _ = 1 to records do C.send c record done;
    C.leave c;
    Alcotest.(check string) name expected (result ())
  in
  let announced = announcing_early_data hello in
  check "the server waits for the next message" announced ~records:4
    "the client left during the handshake";
  check "more than anybody allows" announced ~records:5 "unexpected: too many 0RTT bytes";
  check "not announced" hello ~records:1 "MAC mismatch"

(* A connection gets the certificate that is current when it begins. *)
let renewed directory =
  let pair host =
    let server, key = Credentials.server_for host ~by:Credentials.trusted in
    [ server ], key
  in
  Test_certificate.write_pair directory (pair "old.example");
  let certificate = Test_certificate.(loaded (load directory)) in
  let agree = (Kirin_tls.server certificate).agree ~protocols:[] in
  let is_for wants =
    T.run @@ fun t ->
    let c, flow = C.pair t in
    let server, client =
      Eio.Fiber.pair
        (fun () -> agree (flow :> Eio.Flow.two_way_ty Eio.Resource.t))
        (fun () -> Flow.client (Credentials.client ~wants ()) (C.flow c))
    in
    Result.is_ok server && Result.is_ok client
  in
  let check name expected =
    Alcotest.(check (list bool)) name expected (List.map is_for [ "old.example"; "new.example" ])
  in
  Test_certificate.watched certificate @@ fun _ look ->
  check "the first one" [ true; false ];
  Test_certificate.write_pair directory (pair "new.example");
  Alcotest.(check (list string)) "no problems" [] (look ());
  check "the next one" [ false; true ]

let case name fn = Alcotest.test_case name `Quick fn

let tests =
  [
    ( "server",
      [
        case "a request" (with_server a_request);
        case "a response that is cut" (with_server ~body:cut_body a_response_that_is_cut);
        case "a client that takes nothing" a_client_that_takes_nothing;
        case "protocols" (with_server protocols);
        case "a server without HTTP/2" (with_server ~http2:false without_http2);
        case "failures" (with_server failures);
        case "early data" (with_server early_data);
        case "a new certificate" (Test_certificate.with_directory renewed);
      ] );
  ]
