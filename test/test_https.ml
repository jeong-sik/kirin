(* A site with HTTPS, and what its clients get: real connections and real TLS. How a
   server speaks HTTP/2 is tested in test/http2, by programs of others. *)

module Certificate = Kirin_tls.Certificate
module Client = Kirin_client
module F = Test_frames
module Flow = Kirin_tls.Flow
module S = Test_served

let check = Alcotest.check
let host = "localhost"

(* Nothing in here takes as long. Whoever waits for something that does not come is told
   about it. *)
let seconds_for_a_test = 60.

type site = {
  https : string;  (* where it is *)
  http : string;  (* where somebody arrives who comes without HTTPS *)
  client : Client.t;
  connect : unit -> Flow.t;  (* TLS, and nothing else yet *)
  stop : unit -> unit;
}

let certificate =
  lazy
    (match Certificate.generate [ host ] with
     | Ok certificate -> certificate
     | Error error -> failwith (Fmt.to_to_string Certificate.pp_error error))

(* What clients have to trust. *)
let authority () = List.hd (List.rev (fst (Certificate.current (Lazy.force certificate))))

let port_of : Eio.Net.Sockaddr.stream -> int = function
  | `Tcp (_, port) -> port
  | `Unix _ -> failwith "this is no port"

let with_site ?(domains = 1) routes fn () =
  Eio_main.run @@ fun env ->
  Eio.Time.with_timeout_exn env#clock seconds_for_a_test @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  let stopped, set_stopped = Eio.Promise.create () in
  let config = { Kirin.default_config with port = 0; domains; on_finished = ignore } in
  let serve ?tls handler =
    let address, set_address = Eio.Promise.create () in
    Eio.Fiber.fork ~sw (fun () ->
      Kirin.run ~config ?tls ~stop:stopped ~on_ready:(Eio.Promise.resolve set_address) ~sw ~env
        handler);
    Eio.Promise.await address
  in
  let address = serve routes ~tls:(Kirin_tls.server (Lazy.force certificate)) in
  let https = Fmt.str "https://%s:%d" host (port_of address) in
  let http = Fmt.str "http://%s:%d" host (port_of (serve (Kirin.moved_to https))) in
  let trust = Result.get_ok (Client.Trust.only (X509.Certificate.encode_pem (authority ()))) in
  let connect () =
    let authenticator =
      X509.Authenticator.chain_of_trust [ authority () ]
        ~time:(fun () -> Some (Ptime_clock.now ()))
    in
    let peer_name = Domain_name.host_exn (Domain_name.of_string_exn host) in
    let config =
      match Tls.Config.client ~authenticator ~peer_name () with
      | Ok config -> config
      | Error (`Msg why) -> failwith why
    in
    match Flow.client config (Eio.Net.connect ~sw env#net address) with
    | Ok tls -> tls
    | Error error -> Alcotest.failf "no TLS: %a" Flow.pp_error error
  in
  let stop () = ignore (Eio.Promise.try_resolve set_stopped () : bool) in
  let client = Client.create ~sw ~env ~trust () in
  Fun.protect (fun () -> fn { https; http; client; connect; stop }) ~finally:stop

let body = function
  | Ok { Client.status = `OK; body; _ } -> body
  | Ok { status; _ } -> Alcotest.failf "status %d" (Http.Status.to_int status)
  | Error error -> Alcotest.fail (Client.Error.to_string error)

(* -- Requests --------------------------------------------------------------- *)

let what_was_asked_for req =
  let scheme =
    match Kirin.Request.scheme req with Some `Https -> "https" | Some `Http -> "http" | None -> "?"
  in
  Kirin.text
    (Fmt.str "%s://%s%s" scheme
       (Option.value (Kirin.Request.host req) ~default:"?")
       (Uri.to_string (Kirin.Request.uri req)))

let routes =
  Kirin.router
    [
      Kirin.get "/asked/*" what_was_asked_for;
      Kirin.post "/echo" (fun req -> Kirin.text (Kirin.body req));
    ]

let a_page { https; client; _ } =
  let url = https ^ "/asked/for?a=b" in
  check Alcotest.string "the URL" url (body (Client.get client url))

let without_https { https; http; client; _ } =
  (match Client.get client (http ^ "/asked/for?a=b") with
   | Ok { status; headers; _ } ->
     check Alcotest.int "it is somewhere else" 308 (Http.Status.to_int status);
     check
       Alcotest.(option string)
       "there" (Some (https ^ "/asked/for?a=b"))
       (Http.Header.get headers "location")
   | Error error -> Alcotest.fail (Client.Error.to_string error));
  check Alcotest.string "a client that goes there" (https ^ "/asked/for?a=b")
    (body (Client.get client (http ^ "/asked/for?a=b") ~redirects:1))

(* Longer than all buffers on the way. *)
let a_long_text = String.init 3_000_000 (fun i -> Char.chr (32 + (i * 7 mod 95)))

let long_bodies { https; client; _ } =
  let content = { Client.content_type = "text/plain"; bytes = a_long_text } in
  check Alcotest.bool "it comes back as it was" true
    (body (Client.post client (https ^ "/echo") ~body:content) = a_long_text)

let many_clients { https; client; _ } =
  let ask i =
    let url = Fmt.str "%s/asked/%d" https i in
    check Alcotest.string "the URL" url (body (Client.get client url))
  in
  Eio.Fiber.all (List.init 50 (fun i () -> ask i))

(* -- WebSocket -------------------------------------------------------------- *)

let messages = 200
let length = 10_000

(* It sends of itself while it answers, so two fibers write into one connection. *)
let sends_and_echoes req =
  Kirin.Websocket.upgrade ~origins:`Any req @@ fun ws ->
  let send_all () =
    for _ = 1 to messages do Kirin.Websocket.send ws (Text (String.make length 's')) done
  in
  Eio.Fiber.both send_all (fun () -> Kirin.Websocket.iter (Kirin.Websocket.send ws) ws)

let handshake =
  "GET /ws HTTP/1.1\r\nHost: localhost\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n\
   Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\n\r\n"

(* A frame of the server: the first byte and the payload. *)
let read_frame reader =
  let first = Eio.Buf_read.uint8 reader in
  let length =
    match Eio.Buf_read.uint8 reader with
    | 126 -> Eio.Buf_read.BE.uint16 reader
    | length when length < 126 -> length
    | length -> Alcotest.failf "a frame of %d" length
  in
  first, Eio.Buf_read.take length reader

let text = 0x81
let close = 0x88

let open_websocket { connect; _ } =
  let tls = connect () in
  let flow = Flow.flow tls in
  let reader = Eio.Buf_read.of_flow flow ~max_size:1_000_000 in
  Eio.Flow.copy_string handshake flow;
  check Alcotest.string "the status" "HTTP/1.1 101 Switching Protocols" (Eio.Buf_read.line reader);
  while Eio.Buf_read.line reader <> "" do () done;
  tls, flow, reader

let check_goodbye tls reader =
  check Alcotest.bool "nothing more" true (Eio.Buf_read.at_end_of_input reader);
  check Alcotest.bool "a goodbye" true (Flow.ending tls = Some `Goodbye)

let both_ways_at_the_same_time site =
  let tls, flow, reader = open_websocket site in
  let seen = Hashtbl.create 2 in
  let read_all () =
    for _ = 1 to 2 * messages do
      let kind, payload = read_frame reader in
      check Alcotest.int "a text" text kind;
      check Alcotest.bool "of one of them" true
        (payload = String.make length 's' || payload = String.make length 'c');
      Hashtbl.replace seen payload.[0]
        (1 + Option.value (Hashtbl.find_opt seen payload.[0]) ~default:0)
    done
  in
  let send_all () =
    let frame = F.frame Text (String.make length 'c') in
    for _ = 1 to messages do Eio.Flow.copy_string frame flow done
  in
  Eio.Fiber.both read_all send_all;
  check
    Alcotest.(list (option int))
    "all of them" [ Some messages; Some messages ]
    [ Hashtbl.find_opt seen 's'; Hashtbl.find_opt seen 'c' ];
  let bye = F.code 1000 in
  Eio.Flow.copy_string (F.frame Close bye) flow;
  check Alcotest.(pair int string) "it closes as well" (close, bye) (read_frame reader);
  check_goodbye tls reader

let echoes req =
  Kirin.Websocket.upgrade ~origins:`Any req (fun ws ->
    Kirin.Websocket.iter (Kirin.Websocket.send ws) ws)

let a_server_that_stops site =
  let tls, flow, reader = open_websocket site in
  Eio.Flow.copy_string (F.frame Text "hello") flow;
  check Alcotest.(pair int string) "an echo" (text, "hello") (read_frame reader);
  site.stop ();
  let kind, payload = read_frame reader in
  check Alcotest.int "it closes" close kind;
  check Alcotest.string "because it goes away" (F.code 1001) (String.sub payload 0 2);
  Eio.Flow.copy_string (F.frame Close (F.code 1001)) flow;
  check_goodbye tls reader

(* -- The log ---------------------------------------------------------------- *)

let where_it_runs () =
  let entries =
    S.entries_of @@ fun () ->
    Eio_main.run @@ fun env ->
    Eio.Switch.run @@ fun sw ->
    let run ?tls () =
      Kirin.run ~port:0 ?tls ~stop:(Eio.Promise.create_resolved ()) ~sw ~env routes
    in
    run ();
    run ~tls:(Kirin_tls.server (Lazy.force certificate)) ()
  in
  let scheme { Kirin.Logger.message; _ } =
    List.find_opt
      (fun url -> Test_responses.contains message ("running on " ^ url))
      [ "http://127.0.0.1:"; "https://127.0.0.1:" ]
  in
  check
    Alcotest.(list string)
    "the URLs" [ "http://127.0.0.1:"; "https://127.0.0.1:" ]
    (List.filter_map scheme entries)

let () =
  let test name fn = Alcotest.test_case name `Quick fn in
  let websocket handler = Kirin.router [ Kirin.get "/ws" handler ] in
  Alcotest.run "HTTPS"
    [
      ( "requests",
        [
          test "a page" (with_site routes a_page);
          test "without HTTPS" (with_site routes without_https);
          test "long bodies" (with_site routes long_bodies);
          test "many clients" (with_site routes many_clients);
          test "many clients of several domains" (with_site routes many_clients ~domains:3);
        ] );
      ( "WebSocket",
        [
          test "both ways at the same time"
            (with_site (websocket sends_and_echoes) both_ways_at_the_same_time);
          test "a server that stops" (with_site (websocket echoes) a_server_that_stops);
        ] );
      ("the log", [ test "where it runs" where_it_runs ]);
    ]
