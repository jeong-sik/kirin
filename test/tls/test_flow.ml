module Algorithms = Kirin_tls.Algorithms
module Flow = Kirin_tls.Flow

let run fn () = Eio_mock.Backend.run fn

(* Until everybody waits for something that only the test can do. *)
let settle () = for _ = 1 to 100 do Eio.Fiber.yield () done

(* [fn ()], which is cancelled when it has come as far as it can. *)
let interrupted fn =
  let result = ref None in
  Eio.Fiber.first
    (fun () -> result := Some (match fn () with value -> Ok value | exception exn -> Error exn))
    settle;
  match !result with
  | Some (Ok n) -> Fmt.str "took %d bytes" n
  | Some (Error (Eio.Cancel.Cancelled _)) -> "cancelled"
  | Some (Error exn) -> Printexc.to_string exn
  | None -> "not even begun"

let agreed = function
  | Ok tls -> tls
  | Error error -> Alcotest.failf "%a" Flow.pp_error error

(* The word that TLS has for a failure. *)
let word_for failure =
  Tls.Packet.alert_type_to_string (snd (Tls.Engine.alert_of_failure failure))

(* What became of a handshake. *)
let outcome = function
  | Ok _ -> "agreed"
  | Error Flow.Not_tls -> "not TLS"
  | Error Ended -> "ended"
  | Error (Failed (`Alert alert)) -> "told: " ^ Tls.Packet.alert_type_to_string alert
  | Error (Failed failure) -> "refused: " ^ word_for failure

let write flow text = Eio.Flow.write flow [ Cstruct.of_string text ]

let read flow length =
  let buffer = Cstruct.create length in
  Eio.Flow.read_exact flow buffer;
  Cstruct.to_string buffer

let versions = [ "TLS 1.2", `TLS_1_2; "TLS 1.3", `TLS_1_3 ]

(* A server and a client, both from here. *)
let both ?version ?server_protocols ?client_protocols ?trusts () =
  let version = Option.map (fun version -> version, version) version in
  let one, other = Pipe.create () in
  Eio.Fiber.pair
    (fun () ->
      Flow.server
        (Credentials.server ?version ?alpn_protocols:server_protocols ())
        (Pipe.flow one))
    (fun () ->
      Flow.client
        (Credentials.client ?version ?alpn_protocols:client_protocols ?trusts ())
        (Pipe.flow other))

(* A server from here, and a client that the test speaks for. The connection is the
   end of the server. *)
let with_a_peer () =
  let connection, other = Pipe.create () in
  let tls, peer =
    Eio.Fiber.pair
      (fun () -> agreed (Flow.server (Credentials.server ()) (Pipe.flow connection)))
      (fun () -> Peer.client (Credentials.client ()) other)
  in
  tls, peer, connection

let with_peer fn () =
  Eio_mock.Backend.run @@ fun () ->
  let tls, peer, connection = with_a_peer () in
  fn tls (Flow.flow tls) peer connection

(* Agreeing *)

(* Every byte value, and no part that repeats soon. *)
let some_text size = String.init size (fun i -> Char.chr (((i * 31) + (i / 256)) land 255))

let texts_arrive version () =
  Eio_mock.Backend.run @@ fun () ->
  let server, client = both ~version () in
  let server = Flow.flow (agreed server) and client = Flow.flow (agreed client) in
  let check (who, from, towards) size =
    let text = some_text size in
    let (), got = Eio.Fiber.pair (fun () -> write from text) (fun () -> read towards size) in
    Alcotest.(check bool) (Fmt.str "%d bytes from the %s" size who) true (String.equal text got)
  in
  List.iter
    (fun size ->
      check ("server", server, client) size;
      check ("client", client, server) size)
    [ 1; 16_383; 16_384; 16_385; 65_536; 65_537; 200_000 ]

let protocols () =
  let chosen ?server_protocols ?client_protocols () =
    match both ?server_protocols ?client_protocols () with
    | Ok server, Ok client ->
      Fmt.str "%a, %a"
        Fmt.(option ~none:(any "none") string) (Flow.protocol server)
        Fmt.(option ~none:(any "none") string) (Flow.protocol client)
    | server, client -> Fmt.str "%s, %s" (outcome server) (outcome client)
  in
  let web = [ "h2"; "http/1.1" ] in
  Alcotest.(check string) "the server's first choice" "h2, h2"
    (chosen ~server_protocols:web ~client_protocols:[ "http/1.1"; "h2" ] ());
  Alcotest.(check string) "what the client can do" "http/1.1, http/1.1"
    (chosen ~server_protocols:web ~client_protocols:[ "http/1.1" ] ());
  Alcotest.(check string) "a client that does not say" "none, none"
    (chosen ~server_protocols:web ());
  Alcotest.(check string) "nothing in common"
    "refused: no application protocol, told: no application protocol"
    (chosen ~server_protocols:web ~client_protocols:[ "irc" ] ())

(* What a server with [Algorithms] agrees on with a client that has [ciphers] and [groups],
   which are all that the library has unless given. *)
let chosen ?shows ?ciphers ?groups version =
  let version = version, version in
  let one, other = Pipe.create () in
  let server, (_ : (Flow.t, Flow.error) result) =
    Eio.Fiber.pair
      (fun () ->
        Flow.server
          (Credentials.server ~version ?shows ~ciphers:Algorithms.ciphers
             ~groups:Algorithms.groups ())
          (Pipe.flow one))
      (fun () ->
        Flow.client (Credentials.client ~version ?ciphers ?groups ()) (Pipe.flow other))
  in
  match server with
  | Error _ -> outcome server
  | Ok tls -> (
    match (Flow.session tls).ciphersuite with
    | `AES_128_GCM_SHA256
    | `ECDHE_ECDSA_WITH_AES_128_GCM_SHA256
    | `ECDHE_RSA_WITH_AES_128_GCM_SHA256 -> "AES"
    | `CHACHA20_POLY1305_SHA256
    | `ECDHE_ECDSA_WITH_CHACHA20_POLY1305_SHA256
    | `ECDHE_RSA_WITH_CHACHA20_POLY1305_SHA256 -> "ChaCha20"
    | other -> Fmt.to_to_string Tls.Ciphersuite.pp_ciphersuite other)

let algorithms (name, version) =
  let check what = Alcotest.(check string) (name ^ ", " ^ what) in
  let cheap = if List.mem `GHASH Mirage_crypto.accelerated then "AES" else "ChaCha20" in
  let rsa =
    let key = X509.Private_key.generate ~bits:2048 `RSA in
    let certificate, key =
      Credentials.server_for Credentials.name ~key ~by:Credentials.trusted
    in
    [ certificate ], key
  in
  check "what is cheap here" cheap (chosen version);
  check "the same for a key of RSA" cheap (chosen ~shows:rsa version);
  let without_aes =
    [ `CHACHA20_POLY1305_SHA256; `ECDHE_ECDSA_WITH_CHACHA20_POLY1305_SHA256;
      `ECDHE_RSA_WITH_CHACHA20_POLY1305_SHA256 ]
  and only_aes =
    [ `AES_128_GCM_SHA256; `ECDHE_ECDSA_WITH_AES_128_GCM_SHA256;
      `ECDHE_RSA_WITH_AES_128_GCM_SHA256 ]
  in
  check "a client without AES" "ChaCha20" (chosen ~ciphers:without_aes version);
  check "a client that has nothing else" "AES" (chosen ~ciphers:only_aes version);
  check "a client that wants finite fields" "refused: handshake failure"
    (chosen ~shows:rsa ~groups:[ `FFDHE2048 ] version)

let session () =
  let server, client = both () in
  let server = Flow.session (agreed server) and client = Flow.session (agreed client) in
  Alcotest.(check (option string)) "the server knows which name the client wants"
    (Some Credentials.name)
    (Option.map (fun name -> Domain_name.to_string name) server.own_name);
  Alcotest.(check bool) "the client knows the certificate" true
    (Option.is_some client.peer_certificate)

let not_trusted () =
  let server, client = both ~trusts:[] () in
  Alcotest.(check string) "the client" "refused: bad certificate" (outcome client);
  Alcotest.(check string) "the server hears it" "told: bad certificate" (outcome server)

(* Whoever speaks something else is told apart at once, and not when the time is
   over: here nothing more comes. *)
let without_tls () =
  let one, other = Pipe.create () in
  Eio.Flow.copy_string "GET / HTTP/1.1\r\n\r\n" (Pipe.flow other);
  Alcotest.(check string) "a client" "not TLS"
    (outcome (Flow.server (Credentials.server ()) (Pipe.flow one)));
  let one, other = Pipe.create () in
  Eio.Flow.copy_string "HTTP/1.1 400 Bad Request\r\n\r\n" (Pipe.flow other);
  Alcotest.(check string) "a server" "not TLS"
    (outcome (Flow.client (Credentials.client ()) (Pipe.flow one)))

let ends_too_early () =
  let server ~after =
    let one, other = Pipe.create () in
    Eio.Flow.copy_string after (Pipe.flow other);
    Pipe.cut other;
    outcome (Flow.server (Credentials.server ()) (Pipe.flow one))
  in
  Alcotest.(check string) "nothing" "ended" (server ~after:"");
  Alcotest.(check string) "half a header" "ended" (server ~after:"\x16\x03");
  Alcotest.(check string) "half a record" "ended" (server ~after:"\x16\x03\x01\x01\x00\x01")

(* A client announces a hello of 16 MiB and goes on sending it. *)
let a_hello_without_an_end () =
  let one, other = Pipe.create () in
  let record text = "\x16\x03\x01\x40\x00" ^ text ^ String.make (16_384 - String.length text) 'a' in
  write (Pipe.flow other) (record "\x01\xff\xff\xff");
  for _ = 1 to 40 do write (Pipe.flow other) (record "") done;
  Alcotest.(check string) "it is refused" "refused: unexpected message"
    (outcome (Flow.server (Credentials.server ()) (Pipe.flow one)));
  Alcotest.(check bool) "soon" true (one.incoming.passed < 400_000)

(* Reading *)

let small_reads _ flow peer _ =
  Peer.(send peer (text "one by one"));
  Alcotest.(check string) "the text" "one by one"
    (String.concat "" (List.init 10 (fun _ -> read flow 1)))

let a_read_is_cancelled _ flow peer _ =
  let records = Peer.(encrypt peer (text "one text")) in
  let half = String.length records / 2 in
  Peer.send_bytes peer (String.sub records 0 half);
  Alcotest.(check string) "with half a record" "cancelled"
    (interrupted (fun () -> Eio.Flow.single_read flow (Cstruct.create 100)));
  Peer.send_bytes peer (String.sub records half (String.length records - half));
  Alcotest.(check string) "the next read has all of it" "one text" (read flow 8)

let how_it_ends tls flow =
  let rest = Eio.Flow.read_all flow in
  rest, match Flow.ending tls with
        | Some `Goodbye -> "goodbye"
        | Some `Cut -> "cut"
        | None -> "still there"

let endings () =
  let check name expected end_it =
    with_peer
      (fun tls flow peer _ ->
        Peer.(send peer (text "the end"));
        Alcotest.(check bool) (name ^ ": not yet") true (Flow.ending tls = None);
        end_it peer;
        Alcotest.(check (pair string string)) name ("the end", expected) (how_it_ends tls flow))
      ()
  in
  check "with a goodbye" "goodbye" (fun peer -> Peer.(send peer goodbye));
  check "without one" "cut" (fun (peer : Peer.t) -> Pipe.cut peer.pipe);
  check "inside of a record" "cut" (fun peer ->
    let records = Peer.(encrypt peer (text "never complete")) in
    Peer.send_bytes peer (String.sub records 0 10);
    Pipe.cut peer.pipe)

let a_record_was_changed _ flow (peer : Peer.t) _ =
  let records = Bytes.of_string Peer.(encrypt peer (text "transfer 1")) in
  let last = Bytes.length records - 1 in
  Bytes.set_uint8 records last (Bytes.get_uint8 records last lxor 1);
  Peer.send_bytes peer (Bytes.to_string records);
  let fails name fn =
    match fn () with
    | () -> Alcotest.failf "%s went on" name
    | exception Eio.Io (Flow.E (`Fatal `Bad_mac), _) -> ()
  in
  fails "reading" (fun () -> ignore (read flow 1 : string));
  (match Peer.read peer with
   | exception Peer.Refused (`Alert BAD_RECORD_MAC) -> ()
   | (_ : bool) -> Alcotest.fail "the other side does not know why");
  fails "reading again" (fun () -> ignore (read flow 1 : string));
  fails "writing" (fun () -> write flow "x")

(* It is refused because of its header: here nothing more comes. *)
let a_record_that_is_too_long _ flow peer _ =
  Peer.send_bytes peer "\x17\x03\x03\xff\xff";
  match read flow 1 with
  | (_ : string) -> Alcotest.fail "there was no text"
  | exception Eio.Io (Flow.E failure, _) ->
    Alcotest.(check string) "why" "record overflow" (word_for failure)

let records_without_a_text _ flow peer _ =
  let without_text n = for _ = 1 to n do Peer.(send peer (text "")) done in
  without_text 32;
  Peer.(send peer (text "a"));
  Alcotest.(check string) "some are fine" "a" (read flow 1);
  without_text 33;
  match read flow 1 with
  | (_ : string) -> Alcotest.fail "there was no text"
  | exception Eio.Io (Flow.E (`Fatal (`Unexpected _)), _) -> ()

(* Writing *)

(* What is encrypted waits in memory until the other side has taken it. *)
let a_long_write _ flow peer _ =
  let n = Eio.Flow.single_write flow [ Cstruct.create 1_000_000 ] in
  Alcotest.(check int) "only a part of it" 65_536 n;
  Peer.read_text peer n

let a_write_is_cancelled _ flow peer connection =
  let write_once text =
    interrupted (fun () -> Eio.Flow.single_write flow [ Cstruct.of_string text ])
  in
  let first = String.make 50_000 'a' in
  Pipe.allow connection 1000;
  Alcotest.(check string) "it was encrypted, so it counts" "took 50000 bytes" (write_once first);
  Alcotest.(check string) "this one has only waited" "cancelled" (write_once "never sent");
  Pipe.allow connection max_int;
  write flow "the end";
  Peer.read_text peer (String.length first + 7);
  Alcotest.(check bool) "everything arrives once" true
    (String.equal (first ^ "the end") (Peer.received peer))

let several_write _ flow peer connection =
  let size = 5000 and times = 20 in
  let writer letter () = for _ = 1 to times do write flow (String.make size letter) done in
  Pipe.allow connection 700;
  Eio.Fiber.all
    [ writer 'a'; writer 'b'; writer 'c'; (fun () -> Peer.read_text peer (3 * times * size)) ];
  let received = Peer.received peer in
  let whole i =
    let part = String.sub received (i * size) size in
    String.equal part (String.make size part.[0])
  in
  Alcotest.(check bool) "each write stays in one piece" true
    (List.for_all whole (List.init (3 * times) Fun.id))

(* The other side wants new keys while a write waits in the middle of a record. The
   answer has to come after this record. Anywhere else the other side could not
   read any further, and [Peer] would raise. *)
let new_keys_during_a_write _ flow peer connection =
  let long = String.make 50_000 'a' in
  Pipe.allow connection 1000;
  Eio.Fiber.both
    (fun () -> write flow long; write flow "after")
    (fun () ->
      settle ();
      Peer.(send peer new_keys; send peer (text "ping"));
      Alcotest.(check string) "reading goes on" "ping" (read flow 4);
      Pipe.allow connection max_int;
      Peer.read_text peer (String.length long + 5));
  Alcotest.(check bool) "everything arrives" true
    (String.equal (long ^ "after") (Peer.received peer))

(* The other side reads nothing: perhaps it waits until we have read. *)
let a_read_does_not_wait_for_a_write _ flow peer connection =
  Pipe.allow connection 0;
  Peer.(send peer new_keys; send peer (text "ping"));
  Alcotest.(check string) "the text" "ping" (read flow 4)

let answers_do_not_pile_up _ flow peer connection =
  let times = 40 in
  Pipe.allow connection 0;
  for _ = 1 to times do Peer.(send peer new_keys; send peer (text "x")) done;
  let seen = ref 0 in
  let read_one () = ignore (read flow 1 : string); incr seen in
  Eio.Fiber.first (fun () -> while true do read_one () done) settle;
  Alcotest.(check bool) "reading stops when the answers are not taken" true
    (0 < !seen && !seen < times);
  Pipe.allow connection max_int;
  while !seen < times do read_one () done;
  write flow "done";
  Peer.read_text peer 4;
  Alcotest.(check string) "and goes on when they are" "done" (Peer.received peer)

(* A server that sends through [Output] hears of it in time, though the text is
   encrypted at once and counts as written. *)
let a_client_that_takes_nothing () =
  Eio_mock.Backend.run_full @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.mono_clock env in
  let tls, _, connection = with_a_peer () in
  Pipe.allow connection 1000;
  let timers = Kirin_http.Timers.create ~sw ~tick:0.2 clock in
  let output =
    Kirin_http.Output.(create ~timers ~slices:(slices ()) ~limit:10. (Flow.flow tls))
  in
  let start = Eio.Time.Mono.now clock in
  (match Kirin_http.Output.send output [ String.make 50_000 'a' ] with
   | () -> Alcotest.fail "it counts as sent"
   | exception Kirin_http.Output.Failed failure ->
     Alcotest.(check string) "why it ends" "the client took no data for too long"
       (Fmt.str "%a" Kirin_http.Output.pp_failure failure));
  let took = Mtime.Span.to_float_ns (Mtime.span start (Eio.Time.Mono.now clock)) /. 1e9 in
  Alcotest.(check bool) (Fmt.str "after %g s" took) true (10. <= took && took <= 10.3)

(* The other side has nothing more to say, but it still listens. *)
let a_write_after_the_goodbye tls flow peer _ =
  Peer.(send peer goodbye);
  Alcotest.(check (pair string string)) "it has ended" ("", "goodbye") (how_it_ends tls flow);
  write flow "one more thing";
  Peer.read_text peer 14;
  Alcotest.(check string) "it hears us" "one more thing" (Peer.received peer)

let the_transport_fails _ flow _ connection =
  Pipe.cut connection;
  let fails name =
    match write flow "text" with
    | () -> Alcotest.failf "%s went out" name
    | exception Eio.Io (Eio.Net.E (Connection_reset _), _) -> ()
  in
  fails "a write";
  fails "the next one"

(* The end *)

(* What was left behind goes out first. *)
let a_goodbye_after_a_cancelled_write _ flow (peer : Peer.t) connection =
  let text = String.make 50_000 'a' in
  Pipe.allow connection 1000;
  Alcotest.(check string) "it counts as written" "took 50000 bytes"
    (interrupted (fun () -> Eio.Flow.single_write flow [ Cstruct.of_string text ]));
  Pipe.allow connection max_int;
  Eio.Flow.shutdown flow `Send;
  Peer.read_to_the_end peer;
  Alcotest.(check bool) "all of it arrives" true (String.equal text (Peer.received peer));
  Alcotest.(check bool) "and then the goodbye" true peer.said_goodbye

let shutdown tls flow (peer : Peer.t) _ =
  write flow "last words";
  Eio.Flow.shutdown flow `Send;
  Eio.Flow.shutdown flow `Send;
  Peer.read_to_the_end peer;
  Alcotest.(check string) "the other side has read everything" "last words" (Peer.received peer);
  Alcotest.(check bool) "and the goodbye" true peer.said_goodbye;
  (match write flow "too late" with
   | () -> Alcotest.fail "written after the goodbye"
   | exception Eio.Io (Eio.Net.E (Connection_reset _), _) -> ());
  Peer.(send peer (text "an answer"); send peer goodbye);
  Alcotest.(check (pair string string)) "reading goes on" ("an answer", "goodbye")
    (how_it_ends tls flow)

(* With sockets of the operating system, whose buffers are small and whose writes
   are partial, and both sides sending at the same time. *)
let over_sockets () =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let one, other = Eio_unix.Net.socketpair_stream ~sw () in
  let server, client =
    Eio.Fiber.pair
      (fun () -> agreed (Flow.server (Credentials.server ()) one))
      (fun () -> agreed (Flow.client (Credentials.client ()) other))
  in
  let text = some_text 1_000_000 in
  let exchange tls () =
    let flow = Flow.flow tls in
    Eio.Fiber.pair
      (fun () -> write flow text; Eio.Flow.shutdown flow `Send)
      (fun () -> how_it_ends tls flow)
    |> snd
  in
  let at_server, at_client = Eio.Fiber.pair (exchange server) (exchange client) in
  let check who (got, ending) =
    Alcotest.(check bool) (who ^ ": the text") true (String.equal text got);
    Alcotest.(check string) (who ^ ": the end") "goodbye" ending
  in
  check "the server" at_server;
  check "the client" at_client

let case name fn = Alcotest.test_case name `Quick fn
let peer name fn = case name (with_peer fn)

let tests =
  [
    ( "agreeing",
      List.map (fun (name, version) -> case (name ^ ": texts arrive") (texts_arrive version)) versions
      @ [
          case "the protocol" (run protocols);
          case "ciphers and groups" (run (fun () -> List.iter algorithms versions));
          case "what else is known" (run session);
          case "a certificate that nobody trusts" (run not_trusted);
          case "no TLS at all" (run without_tls);
          case "the connection ends too early" (run ends_too_early);
          case "a hello without an end" (run a_hello_without_an_end);
        ] );
    ( "reading",
      [
        peer "byte by byte" small_reads;
        peer "a read is cancelled" a_read_is_cancelled;
        case "goodbye and cut" endings;
        peer "a record was changed" a_record_was_changed;
        peer "a record that is too long" a_record_that_is_too_long;
        peer "records without a text" records_without_a_text;
      ] );
    ( "writing",
      [
        peer "a long write" a_long_write;
        peer "a write is cancelled" a_write_is_cancelled;
        peer "several write" several_write;
        peer "new keys during a write" new_keys_during_a_write;
        peer "a read does not wait for a write" a_read_does_not_wait_for_a_write;
        peer "answers do not pile up" answers_do_not_pile_up;
        peer "after the goodbye of the other side" a_write_after_the_goodbye;
        peer "the transport fails" the_transport_fails;
        case "a client that takes nothing" a_client_that_takes_nothing;
      ] );
    ( "the end",
      [
        peer "after a write that was cancelled" a_goodbye_after_a_cancelled_write;
        peer "shutdown" shutdown;
        case "over sockets" over_sockets;
      ] );
  ]
