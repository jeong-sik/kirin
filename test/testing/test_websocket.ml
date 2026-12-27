(* A page with a WebSocket, and the server of kirin at the other end. *)

module T = Kirin_testing
module W = T.Websocket
module Client = Kirin_client

let origin = "http://localhost"
let url = "ws://localhost/chat"

let message =
  let print ppf : W.message -> unit = function
    | Text text -> Fmt.pf ppf "Text %S" text
    | Binary bytes -> Fmt.pf ppf "Binary %S" bytes
  in
  Alcotest.testable print ( = )

let check_message = Alcotest.(check (option message))
let check_end = Alcotest.(check (pair int string))

(* [fn] and a page that has connected to a server where [run] serves the WebSocket. *)
let with_page ?ping_every run fn =
  T.run @@ fun t ->
  T.serve t origin (fun req -> Kirin.Websocket.upgrade ?ping_every req run);
  fn t (W.connect t url)

let echo ws = Kirin.Websocket.(iter (send ws) ws)

let messages () =
  with_page echo @@ fun _ ws ->
  let long = String.init 100_000 (fun i -> Char.chr (i mod 256)) in
  List.iter
    (fun sent ->
      W.send ws sent;
      check_message "it comes back" (Some sent) (W.receive ws))
    [ Text ""; Text "안녕"; Binary "\000\255"; Binary long ];
  W.send ws (Text "one");
  W.send ws (Text "two");
  W.close ws;
  check_message "the answers to what was sent before" (Some (Text "one")) (W.receive ws);
  check_message "all of them" (Some (Text "two")) (W.receive ws);
  check_message "the end" None (W.receive ws);
  check_message "which stays" None (W.receive ws);
  match W.send ws (Text "three") with
  | () -> Alcotest.fail "the connection has ended"
  | exception Failure _ -> ()

let the_end () =
  let ends name expected run =
    with_page run @@ fun _ ws ->
    check_end name expected (W.closed ws);
    check_message name None (W.receive ws)
  in
  ends "the function returns" (1000, "") ignore;
  ends "a code of the application" (4001, "log in again")
    (Kirin.Websocket.close ~code:4001 ~reason:"log in again");
  let entries =
    Test_served.entries_of ~min_level:Warn (fun () ->
      ends "the function raises" (1011, "") (fun _ -> raise Exit))
  in
  Alcotest.(check int) "with a line in the log" 1 (List.length entries);
  with_page echo @@ fun _ ws ->
  W.close ws ~code:4002 ~reason:"bye";
  check_end "the server says the code back" (4002, "") (W.closed ws)

(* The function of the server looks for messages after a second, and finds the end. *)
let goodbye () =
  let run ws =
    Kirin.Time_compat.sleep 1.;
    Kirin.Websocket.iter ignore ws
  in
  with_page run @@ fun t ws ->
  let before = T.now t in
  W.close ws;
  Alcotest.(check (float 0.3)) "close waits for the server" 1. (T.now t -. before)

(* To the key that every page of a test sends. *)
let answer_to_the_key = "s3pPLMBiTxaQ9kYGzzhZRbK+xOo="

(* A server that is not the one of kirin. *)
let strange_server ?(answer = answer_to_the_key) ?(headers = []) run _req =
  let headers = ("Sec-WebSocket-Accept", answer) :: headers in
  Kirin.Response.upgrade ~protocol:"websocket" ~headers run

let strange_ends () =
  let ends name expected bytes =
    T.run @@ fun t ->
    let run ({ output; _ } : Kirin.Response.upgraded) =
      Kirin_http.Output.send output [ bytes ]
    in
    T.serve t origin (strange_server run);
    let ws = W.connect t url in
    check_end name expected (W.closed ws)
  in
  ends "no goodbye" (1006, "") "";
  ends "a goodbye without a code" (1005, "") "\x88\x00";
  ends "in the middle of a message" (1006, "") "\x81\x05Hel"

(* What the server gets to know of the page. *)
let the_request () =
  T.run @@ fun t ->
  let said = ref [] in
  let handler req =
    match Kirin.Request.path req with
    | "/login" -> Kirin.add_header "Set-Cookie" "id=ann" (Kirin.text "hello")
    | _ ->
      let field name = Option.value (Kirin.header name req) ~default:"-" in
      said := [ field "origin"; field "cookie"; field "x-page"; field "host" ];
      Kirin.Websocket.upgrade req ignore
  in
  T.serve t "http://localhost:8000" handler;
  let url = "ws://localhost:8000/chat" in
  let check name expected = Alcotest.(check (list string)) name expected !said in
  ignore (W.connect t url);
  check "of itself" [ "http://localhost:8000"; "-"; "-"; "localhost:8000" ];
  let ann = T.visitor t in
  ignore (T.ok (Client.get ann "http://localhost:8000/login"));
  ignore (W.connect t url ~visitor:ann ~headers:[ "X-Page", "1" ]);
  check "of a visitor" [ "http://localhost:8000"; "id=ann"; "1"; "localhost:8000" ];
  let stranger = "https://another-site.example" in
  match W.connect t url ~visitor:ann ~headers:[ "Origin", stranger ] with
  | _ -> Alcotest.fail "the server lets another site in"
  | exception W.Refused { status; body; _ } ->
    check "of another site" [ stranger; "id=ann"; "-"; "localhost:8000" ];
    Alcotest.(check int) "it is refused" 403 (Http.Status.to_int status);
    Alcotest.(check bool) "with a reason" true (body <> "")

(* The cookies of the answer count, whatever it says. *)
let cookies () =
  T.run @@ fun t ->
  let handler req =
    let answer =
      match Kirin.Request.path req with
      | "/chat" -> Kirin.Websocket.upgrade req ignore
      | _ -> Kirin.with_status `Forbidden (Kirin.text "no")
    in
    Kirin.add_header "Set-Cookie" ("seen=" ^ Kirin.Request.path req) answer
  in
  T.serve t origin handler;
  let ann = T.visitor t in
  let check name expected =
    let cookies = Client.cookies ann (Result.get_ok (Client.Url.of_string origin)) in
    Alcotest.(check (list (pair string string))) name expected cookies
  in
  ignore (W.connect t url ~visitor:ann);
  check "of a page that is let in" [ "seen", "/chat" ];
  (match W.connect t "ws://localhost/private" ~visitor:ann with
   | _ -> Alcotest.fail "nobody is let in"
   | exception W.Refused _ -> ());
  check "and of one that is not" [ "seen", "/private" ]

let protocol = "Sec-WebSocket-Protocol"

let protocols () =
  let chosen ?protocols ?headers () =
    T.run @@ fun t ->
    let upgrade req = Kirin.Websocket.upgrade req ignore ~protocols:[ "v2"; "v1" ] in
    T.serve t origin upgrade;
    W.protocol (W.connect t url ?protocols ?headers)
  in
  let check = Alcotest.(check (option string)) in
  check "the one that the server likes best" (Some "v2") (chosen () ~protocols:[ "v1"; "v2" ]);
  check "the one that both speak" (Some "v1") (chosen () ~protocols:[ "v0"; "v1" ]);
  check "none" None (chosen ());
  check "an offer that the test writes itself" (Some "v1")
    (chosen () ~headers:[ String.lowercase_ascii protocol, "v0, v1" ])

(* A server says 101, and a browser goes away nevertheless. *)
let check_goes_away name connect =
  match connect () with
  | (_ : W.t) -> Alcotest.failf "%s: a browser opens nothing" name
  | exception W.Refused { status; body; _ } ->
    Alcotest.(check int) name 101 (Http.Status.to_int status);
    Alcotest.(check bool) (name ^ ": " ^ body) true
      (String.starts_with ~prefix:"A browser goes away: " body)

(* What RFC 6455 §4.1 wants from the answer, and nothing else. *)
let upgrade = "Upgrade: websocket"
let connection = "Connection: Upgrade"
let accept = "Sec-WebSocket-Accept: " ^ answer_to_the_key

let handshake () =
  let says t fields =
    let lines = ("HTTP/1.1 101 Switching Protocols" :: fields) @ [ ""; "" ] in
    T.serve_by_hand t origin (Eio.Flow.copy_string (String.concat "\r\n" lines))
  in
  let refused name ?headers fields =
    T.run @@ fun t ->
    says t fields;
    check_goes_away name (fun () -> W.connect t url ?headers)
  in
  let opens name ?headers fields =
    T.run @@ fun t ->
    says t fields;
    check_end name (1006, "") (W.closed (W.connect t url ?headers))
  in
  let extension text = "Sec-WebSocket-Extensions: " ^ text in
  let offer = [ "Sec-WebSocket-Extensions", "x-one, permessage-deflate; client_max_window_bits" ] in
  opens "all that it takes" [ upgrade; connection; accept ];
  opens "in other words" [ "upgrade: WebSocket"; "connection: keep-alive, upgrade"; accept ];
  opens "in two fields" [ upgrade; "Connection: keep-alive"; connection; accept ];
  opens "an extension of the test" ~headers:offer
    [ upgrade; connection; accept; extension "permessage-deflate; server_no_context_takeover" ];
  refused "no upgrade" [ connection; accept ];
  refused "to another protocol" [ "Upgrade: h2c"; connection; accept ];
  refused "to two of them" [ "Upgrade: websocket, h2c"; connection; accept ];
  refused "not for this connection" [ upgrade; accept ];
  refused "it says something else about it" [ upgrade; "Connection: keep-alive"; accept ];
  refused "no answer to the key" [ upgrade; connection ];
  refused "two answers" [ upgrade; connection; accept; accept ];
  refused "an extension" [ upgrade; connection; accept; extension "permessage-deflate" ];
  refused "another extension" ~headers:offer
    [ upgrade; connection; accept; extension "permessage-deflate, x-two" ]

let no_agreement () =
  let refused name ?protocols ?headers handler =
    T.run @@ fun t ->
    T.serve t origin handler;
    check_goes_away name (fun () -> W.connect t url ?protocols ?headers)
  in
  let speaks protocols req = Kirin.Websocket.upgrade req ignore ~protocols in
  let says names = strange_server ignore ~headers:(List.map (fun name -> protocol, name) names) in
  refused "the server speaks no subprotocol" (speaks []) ~protocols:[ "v1" ];
  refused "it speaks others" (speaks [ "v2"; "v3" ]) ~protocols:[ "v0"; "v1" ];
  refused "the offer is in the headers" (speaks []) ~headers:[ protocol, "v1" ];
  refused "nobody has asked for one" (says [ "v1" ]);
  refused "it chooses another one" (says [ "v2" ]) ~protocols:[ "v1" ];
  refused "it chooses two" (says [ "v1"; "v2" ]) ~protocols:[ "v1"; "v2" ];
  refused "in one field" (says [ "v1, v2" ]) ~protocols:[ "v1"; "v2" ];
  refused "it has not read the key" (strange_server ignore ~answer:"the answer to another key");
  T.run @@ fun t ->
  let has_ended = ref false in
  let run ws =
    Kirin.Websocket.iter ignore ws;
    has_ended := true
  in
  T.serve t origin (fun req -> Kirin.Websocket.upgrade req run);
  (match W.connect t url ~protocols:[ "v1" ] with
   | _ -> Alcotest.fail "a browser opens nothing"
   | exception W.Refused _ -> ());
  T.sleep t 0.;
  Alcotest.(check bool) "the server notices that it has gone" true !has_ended

let nobody () =
  T.run @@ fun t ->
  (match W.connect t url with
   | _ -> Alcotest.fail "nobody is there"
   | exception Failure _ -> ());
  match W.connect t "http://localhost/chat" with
  | _ -> Alcotest.fail "this is no address of a WebSocket"
  | exception Invalid_argument _ -> ()

(* The server asks every [ping_every] seconds whether the page is still there. *)
let vanished () =
  let gone_at = ref None in
  let run ws =
    Kirin.Websocket.iter ignore ws;
    gone_at := Some (Kirin.Time_compat.now ())
  in
  with_page ~ping_every:10. run @@ fun t ws ->
  T.sleep t 3600.;
  Alcotest.(check bool) "a page that answers stays" true (!gone_at = None);
  let before = T.now t in
  W.vanish ws;
  T.sleep t 3600.;
  match !gone_at with
  | None -> Alcotest.fail "the server has not noticed it"
  | Some time ->
    let after = time -. before in
    if after < 10. || after > 21. then Alcotest.failf "it was noticed after %g seconds" after

let with_tls () =
  T.run @@ fun t ->
  T.serve t "https://chat.example" (fun req -> Kirin.Websocket.upgrade req echo);
  let ws = W.connect t "wss://chat.example/" in
  W.send ws (Text "hello");
  check_message "it comes back" (Some (Text "hello")) (W.receive ws);
  W.close ws;
  check_end "the end" (1000, "") (W.closed ws)

let tests =
  [
    "messages", `Quick, messages;
    "the end", `Quick, the_end;
    "goodbye", `Quick, goodbye;
    "strange ends", `Quick, strange_ends;
    "the request", `Quick, the_request;
    "cookies", `Quick, cookies;
    "subprotocols", `Quick, protocols;
    "the handshake", `Quick, handshake;
    "no agreement", `Quick, no_agreement;
    "nobody is there", `Quick, nobody;
    "a page that has vanished", `Quick, vanished;
    "TLS", `Quick, with_tls;
  ]
