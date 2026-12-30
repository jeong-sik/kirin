(* WebSocket connections, on a clock that needs no waiting. The client's side
   has a codec of its own: a mistake in that of the library cannot hide behind
   itself. *)

module C = Test_client
module T = Test_responses
module Ws = Kirin.Websocket
module Limits = Kirin.Limits

let secret = "secret-db-password"

(* -- the client's side ------------------------------------------------------ *)

type opcode = Continuation | Text | Binary | Close | Ping | Pong

let opcodes = [ Continuation, 0; Text, 1; Binary, 2; Close, 8; Ping, 9; Pong, 10 ]
let mask = "\x12\x34\x56\x78"

(* RFC 6455 §5.2. [bits] is FIN and the three reserved bits. *)
let raw_frame ?(bits = 0x80) ?(masked = true) opcode payload =
  let b = Buffer.create (String.length payload + 14) in
  let mask_bit = if masked then 0x80 else 0 in
  let length = String.length payload in
  Buffer.add_uint8 b (bits lor opcode);
  if length < 126 then Buffer.add_uint8 b (mask_bit lor length)
  else if length < 65536 then begin
    Buffer.add_uint8 b (mask_bit lor 126);
    Buffer.add_uint16_be b length
  end
  else begin
    Buffer.add_uint8 b (mask_bit lor 127);
    Buffer.add_int64_be b (Int64.of_int length)
  end;
  if masked then begin
    Buffer.add_string b mask;
    String.iteri
      (fun i c -> Buffer.add_uint8 b (Char.code c lxor Char.code mask.[i land 3]))
      payload
  end
  else Buffer.add_string b payload;
  Buffer.contents b

let frame ?bits ?masked opcode payload = raw_frame ?bits ?masked (List.assoc opcode opcodes) payload

(* More of the message follows. *)
let first_part opcode payload = frame ~bits:0 opcode payload

let code n = Printf.sprintf "%c%c" (Char.chr (n lsr 8)) (Char.chr (n land 255))

let after_the_head c =
  let received = C.received c in
  match T.find_from received "\r\n\r\n" 0 with
  | None -> Alcotest.failf "no response: %S" received
  | Some i -> String.sub received (i + 4) (String.length received - i - 4)

type seen = Frame of opcode * string | Part_of_a_frame of int  (* bytes *)

let pp_seen ppf = function
  | Part_of_a_frame n -> Fmt.pf ppf "%d bytes of a frame" n
  | Frame (opcode, payload) ->
    let name =
      match opcode with
      | Continuation -> "Continuation" | Text -> "Text" | Binary -> "Binary" | Close -> "Close"
      | Ping -> "Ping" | Pong -> "Pong"
    in
    if String.length payload < 100 then Fmt.pf ppf "%s %S" name payload
    else Fmt.pf ppf "%s of %d bytes" name (String.length payload)

(* What the server has sent. It does not split messages, never masks, and uses
   the shortest form of a length. *)
let seen c =
  let bytes = after_the_head c in
  let rec go at acc =
    let left = String.length bytes - at in
    let cut () = List.rev (Part_of_a_frame left :: acc) in
    if left = 0 then List.rev acc
    else if left < 2 then cut ()
    else
      let first = Char.code bytes.[at] and short = Char.code bytes.[at + 1] in
      let opcode =
        match List.find_opt (fun (_, n) -> first = 0x80 lor n) opcodes with
        | Some (opcode, _) -> opcode
        | None -> Alcotest.failf "a frame begins with %#x" first
      in
      let header = match short with 126 -> 4 | 127 -> 10 | _ -> 2 in
      if left < header then cut ()
      else
        let length =
          match short with
          | 126 -> String.get_uint16_be bytes (at + 2)
          | 127 -> Int64.to_int (String.get_int64_be bytes (at + 2))
          | n when n < 126 -> n
          | n -> Alcotest.failf "the length is %#x" n
        in
        let shortest = if length < 126 then 2 else if length < 65536 then 4 else 10 in
        Alcotest.(check int) "the shortest form of the length" shortest header;
        if left < header + length then cut ()
        else
          go (at + header + length)
            (Frame (opcode, String.sub bytes (at + header) length) :: acc)
  in
  go 0 []

let is_control = function
  | Frame ((Ping | Pong), _) -> true
  | Frame ((Continuation | Text | Binary | Close), _) | Part_of_a_frame _ -> false

let frames = Alcotest.(list (testable pp_seen ( = )))
let check_seen name expected c = Alcotest.check frames name expected (seen c)

(* The key is the one of RFC 6455 §1.3. *)
let fields =
  [ "Upgrade", "websocket"; "Connection", "Upgrade";
    "Sec-WebSocket-Key", "dGhlIHNhbXBsZSBub25jZQ=="; "Sec-WebSocket-Version", "13" ]

let without name = List.filter (fun (n, _) -> n <> name) fields
let but name values = without name @ List.map (fun value -> name, value) values

let ask ?(meth = "GET") ?(version = "1.1") ?(host = "example.com") fields =
  let lines =
    Printf.sprintf "%s / HTTP/%s" meth version
    :: ("Host: " ^ host)
    :: List.map (fun (name, value) -> name ^ ": " ^ value) fields
  in
  String.concat "\r\n" lines ^ "\r\n\r\n"

(* A handler, for a request that came over a connection. *)
let serve handler request = Kirin.Response.to_http (handler (Kirin.Request.of_connection request))

(* [connect run fn] calls [fn] with a client that has sent a handshake, and
   [run] with the server's side of its connection. *)
let connect ?limits ?origins ?protocols ?max_message ?ping_every ?(fields = fields) run fn =
  let respond ~sleep =
    serve (fun req ->
      Ws.upgrade ?origins ?protocols ?max_message ?ping_every req (run ~sleep))
  in
  C.with_client ?limits respond @@ fun c ->
  C.send c (ask fields);
  fn c

let big = String.make 300_000 'x'
let echo ~sleep:_ ws = Ws.iter (Ws.send ws) ws
let listen ~sleep:_ ws = Ws.iter ignore ws

let check_troubles name expected (c : C.t) =
  Alcotest.(check (list string)) (name ^ ": failures") [] c.failures;
  Alcotest.(check (list string)) (name ^ ": troubles") expected c.troubles

(* Whatever a limit is, it ends up to a tick later. *)
let check_time name expected at =
  if at < expected || at > expected +. 1.1 then
    Alcotest.failf "%s: at %gs, not at %gs" name at expected

(* The server has ended its side of the connection at this time. The client, who
   has seen that, leaves, and the function has returned at [over]. *)
let check_end name ?over expected (c : C.t) =
  if Option.is_some over then C.leave c;
  let done_at = C.await_closed c in
  Option.iter (fun expected -> check_time (name ^ ": over") expected done_at) over;
  match c.shut_down_at with
  | None -> Alcotest.failf "%s: the client is not told" name
  | Some at -> check_time name expected at

(* What a function of the application notes. *)
let notes () =
  let list = ref [] in
  (fun s -> list := s :: !list), (fun () -> List.rev !list)

let show = function
  | None -> "end"
  | Some (Ws.Text s) -> "text " ^ s
  | Some (Ws.Binary s) -> "binary " ^ s

let check_notes name expected notes = Alcotest.(check (list string)) name expected (notes ())

let check_closed name ws fn =
  match fn () with
  | () -> Alcotest.failf "%s: it can be used" name
  | exception Ws.Closed ended when ended == ws -> ()

(* -- the handshake ---------------------------------------------------------- *)

let the_example_of_the_rfc () =
  connect echo @@ fun c ->
  c.sleep 1.;
  Alcotest.(check string) "the response"
    "HTTP/1.1 101 Switching Protocols\r\n\
     upgrade: websocket\r\n\
     sec-websocket-accept: s3pPLMBiTxaQ9kYGzzhZRbK+xOo=\r\n\
     connection: upgrade\r\n\
     date: Thu, 01 Jan 1970 00:00:00 GMT\r\n\r\n"
    (C.received c)

(* The answer to a request that comes before its body, or before frames. *)
let first_answer c =
  let received = C.received c in
  let head_end = Option.get (T.find_from received "\r\n\r\n" 0) + 4 in
  List.hd (T.responses ~meths:[ "HEAD" ] (String.sub received 0 head_end))

(* The first answer, how many there are to this request and to another one after
   it, and how often the function was called. *)
let answers ?origins wire =
  let calls = ref 0 and handled = ref 0 in
  let respond ~sleep:_ =
    serve (fun req ->
      incr handled;
      Ws.upgrade ?origins req (fun _ -> incr calls))
  in
  C.with_client respond @@ fun c ->
  C.send c wire;
  C.send c (ask [ "Connection", "close" ]);
  ignore (C.await_closed c : float);
  check_troubles "handshake" [] c;
  first_answer c, !handled, !calls

let accepted_requests () =
  let check name fields =
    connect ~fields echo @@ fun c ->
    c.sleep 1.;
    C.send c (frame Text "hello");
    c.sleep 1.;
    check_seen name [ Frame (Text, "hello") ] c;
    Alcotest.(check (option string)) (name ^ ": extensions") None
      (T.header "sec-websocket-extensions" (first_answer c))
  in
  check "with an offer of compression"
    (("Sec-WebSocket-Extensions", "permessage-deflate; client_max_window_bits") :: fields);
  check "of Firefox" (but "Connection" [ "keep-alive, Upgrade" ]);
  check "in other case"
    (List.map
       (fun (name, value) ->
         ( String.uppercase_ascii name,
           match name with "Upgrade" | "Connection" -> String.uppercase_ascii value | _ -> value ))
       fields);
  check "with a list" (but "Upgrade" [ "h2c, websocket" ]);
  check "with two fields" (but "Connection" [ "keep-alive"; "Upgrade" ])

let refused_requests () =
  let check name ?meth ?version ?(version_field = None) status fields =
    let first, handled, calls = answers (ask ?meth ?version fields) in
    Alcotest.(check int) (name ^ ": status") status first.T.status;
    let upgrade = if status = 426 then Some "websocket" else None in
    Alcotest.(check (option string)) (name ^ ": Upgrade") upgrade (T.header "upgrade" first);
    Alcotest.(check (option string)) (name ^ ": Sec-WebSocket-Version") version_field
      (T.header "sec-websocket-version" first);
    Alcotest.(check int) (name ^ ": the connection goes on")
      (if version = Some "1.0" then 1 else 2)
      handled;
    Alcotest.(check int) (name ^ ": calls") 0 calls
  in
  check "an ordinary request" 426 [];
  check "no Upgrade" 426 (without "Upgrade");
  check "another protocol" 426 (but "Upgrade" [ "h2c" ]);
  check "a protocol with a longer name" 426 (but "Upgrade" [ "websocket2" ]);
  check "no Connection" 426 (without "Connection");
  check "Connection without upgrade" 426 (but "Connection" [ "keep-alive" ]);
  check "another method" ~meth:"POST" 426 fields;
  check "HTTP/1.0" ~version:"1.0" 426 fields;
  let version_field = Some "13" in
  check "no version" ~version_field 426 (without "Sec-WebSocket-Version");
  check "an old version" ~version_field 426 (but "Sec-WebSocket-Version" [ "8" ]);
  check "two versions" ~version_field 426 (but "Sec-WebSocket-Version" [ "13"; "8" ]);
  check "a list of versions" ~version_field 426 (but "Sec-WebSocket-Version" [ "13, 8" ]);
  let key name values = check name 400 (but "Sec-WebSocket-Key" values) in
  key "no key" [];
  key "an empty key" [ "" ];
  key "15 bytes" [ Base64.encode_string (String.make 15 'a') ];
  key "17 bytes" [ Base64.encode_string (String.make 17 'a') ];
  key "not base64" [ "dGhlIHNhbXBsZSBub25jZ===" ];
  key "two keys" [ "dGhlIHNhbXBsZSBub25jZQ=="; "dGhlIHNhbXBsZSBub25jZQ==" ];
  let protocols name values =
    check name 400 (List.map (fun value -> "Sec-WebSocket-Protocol", value) values @ fields)
  in
  protocols "a protocol that is no token" [ "a b" ];
  protocols "one of two is no token" [ "a"; "b, c;d" ];
  protocols "no protocol in the list" [ " , " ]

let pages () =
  let check name ?origins ?(host = "example.com") ?origin allowed =
    let fields = Option.fold origin ~none:fields ~some:(fun origin -> ("Origin", origin) :: fields) in
    let first, _, calls = answers ?origins (ask ~host fields) in
    Alcotest.(check int) (name ^ ": calls") (if allowed then 1 else 0) calls;
    Alcotest.(check int) name (if allowed then 101 else 403) first.T.status
  in
  check "not a browser" true;
  check "the same page" ~origin:"http://example.com" true;
  check "behind a proxy that ends TLS" ~origin:"https://example.com" true;
  check "in other case" ~host:"Example.com" ~origin:"http://example.COM" true;
  check "with a port" ~host:"localhost:8000" ~origin:"http://localhost:8000" true;
  check "another port" ~host:"localhost:8000" ~origin:"http://localhost:3000" false;
  check "no port" ~host:"localhost:8000" ~origin:"http://localhost" false;
  check "another page" ~origin:"http://example.org" false;
  check "a longer name" ~origin:"http://example.com.evil.org" false;
  check "a subdomain" ~origin:"http://a.example.com" false;
  check "a page without an origin" ~origin:"null" false;
  check "not an origin" ~origin:"example.com" false;
  check "a path" ~origin:"http://evil.org/example.com" false;
  let origins = `Only [ "https://a.org"; "https://b.org:8000" ] in
  check "one of a list" ~origins ~origin:"https://b.org:8000" true;
  check "one of a list, in other case" ~origins ~origin:"https://A.org" true;
  check "another scheme" ~origins ~origin:"http://a.org" false;
  check "without its port" ~origins ~origin:"https://b.org" false;
  check "the same page, which is not in the list" ~origins ~origin:"https://example.com" false;
  check "not a browser, with a list" ~origins true;
  check "any page" ~origins:`Any ~origin:"http://evil.org" true;
  check "any page without an origin" ~origins:`Any ~origin:"null" true;
  check "a page without an origin, in the list" ~origins:(`Only [ "null" ]) ~origin:"null" true

let subprotocols () =
  let check name ?protocols ?(offered = []) expected =
    let told = ref (Some "not called") in
    let fields = List.map (fun value -> "Sec-WebSocket-Protocol", value) offered @ fields in
    connect ?protocols ~fields (fun ~sleep:_ ws -> told := Ws.protocol ws) @@ fun c ->
    C.leave c;
    ignore (C.await_closed c : float);
    Alcotest.(check (option string)) (name ^ ": the client") expected
      (T.header "sec-websocket-protocol" (first_answer c));
    Alcotest.(check (option string)) (name ^ ": the server") expected !told
  in
  check "nobody has one" None;
  check "the client has one" ~offered:[ "a" ] None;
  check "the server has one" ~protocols:[ "a" ] None;
  check "both have one" ~protocols:[ "a" ] ~offered:[ "a" ] (Some "a");
  check "the server prefers" ~protocols:[ "b"; "a" ] ~offered:[ "a, b" ] (Some "b");
  check "the second of two fields" ~protocols:[ "b" ] ~offered:[ "a"; "b" ] (Some "b");
  check "the first of two fields" ~protocols:[ "a" ] ~offered:[ "a"; "b" ] (Some "a");
  check "an empty place in the list" ~protocols:[ "b" ] ~offered:[ "a, , b" ] (Some "b");
  check "not the same" ~protocols:[ "a" ] ~offered:[ "b" ] None;
  check "not in the same case" ~protocols:[ "a" ] ~offered:[ "A" ] None

let misuse () =
  let request = Kirin.Request.make `GET "/" in
  let check name why upgrade =
    Alcotest.check_raises name (Invalid_argument ("Websocket.upgrade: " ^ why)) (fun () ->
      ignore (upgrade request ignore : Kirin.Response.t))
  in
  check "no room" "max_message has to be positive" (Ws.upgrade ~max_message:0);
  check "pings without end" "ping_every has to be positive" (Ws.upgrade ~ping_every:0.);
  check "not a time" "ping_every has to be positive" (Ws.upgrade ~ping_every:nan);
  check "two protocols in one" "a protocol has to be a token" (Ws.upgrade ~protocols:[ "a, b" ]);
  let origin name text =
    check name "an origin has to look like https://example.com"
      (Ws.upgrade ~origins:(`Only [ "https://a.org"; text ]))
  in
  origin "the address of a page" "https://example.com/";
  origin "only a host" "example.com";
  origin "no scheme" "//example.com"

(* -- messages --------------------------------------------------------------- *)

let messages () =
  let wire =
    ask fields ^ frame Text "hello" ^ frame Binary "\x00\xff" ^ frame Text ""
    ^ first_part Text "fra" ^ frame Ping "a" ^ first_part Continuation "g\xec\x95"
    ^ frame Continuation "\x88ments"
    ^ frame Text "안녕" ^ frame Close (code 1000 ^ "bye")
  in
  let expected =
    [ Frame (Text, "hello"); Frame (Binary, "\x00\xff"); Frame (Text, ""); Frame (Text, "frag안ments");
      Frame (Text, "안녕"); Frame (Close, code 1000) ]
  in
  for cut = 0 to String.length wire do
    let name = Printf.sprintf "cut at %d" cut in
    C.with_client (fun ~sleep -> serve (fun req -> Ws.upgrade req (echo ~sleep)))
    @@ fun c ->
    C.send c (String.sub wire 0 cut);
    c.sleep 0.1;
    C.send c (String.sub wire cut (String.length wire - cut));
    c.sleep 1.;
    (* A pong can overtake the messages. *)
    let control, others = List.partition is_control (seen c) in
    Alcotest.check frames name expected others;
    Alcotest.check frames (name ^ ": pongs") [ Frame (Pong, "a") ] control;
    check_end name 0. c;
    check_troubles name [] c
  done

let lengths () =
  connect echo @@ fun c ->
  let check opcode length =
    let payload = String.init length (fun i -> Char.chr (97 + (i mod 23))) in
    c.sleep 1.;
    Buffer.clear c.received;
    Buffer.add_string c.received "\r\n\r\n";
    C.send c (frame opcode payload);
    c.sleep 1.;
    check_seen (string_of_int length) [ Frame (opcode, payload) ] c
  in
  List.iter (check Binary) [ 0; 1; 125; 126; 127; 65535; 65536; 1024 * 1024 ];
  List.iter (check Text) [ 0; 1; 125; 126; 127; 65535; 65536; 1024 * 1024 ];
  connect ~max_message:max_int echo @@ fun c ->
  C.send c (frame Binary big);
  c.sleep 1.;
  check_seen "no limit at all" [ Frame (Binary, big) ] c

(* The messages wait while the application is busy, and keep their order. *)
let one_after_another () =
  let note, noted = notes () in
  let work ~sleep message =
    note (show (Some message));
    sleep 1.;
    note "done"
  in
  connect ~ping_every:infinity (fun ~sleep ws -> Ws.iter (work ~sleep) ws) @@ fun c ->
  let words = List.init 100 string_of_int in
  C.send c (String.concat "" (List.map (frame Text) words));
  c.sleep 200.;
  check_notes "in order" (List.concat_map (fun word -> [ "text " ^ word; "done" ]) words) noted

(* Each message goes to one of the fibers that wait. *)
let several_receivers () =
  let note, noted = notes () in
  let receiver name ws () =
    let rec go () =
      match Ws.receive ws with
      | None -> ()
      | Some message -> note (name ^ " " ^ show (Some message)); go ()
    in
    go ()
  in
  connect (fun ~sleep:_ ws -> Eio.Fiber.both (receiver "1:" ws) (receiver "2:" ws)) @@ fun c ->
  List.iter (fun word -> C.send c (frame Text word); c.sleep 1.) [ "a"; "b"; "c" ];
  C.send c (frame Text "d" ^ frame Text "e" ^ frame Close "");
  check_end "both see the end" 3. c;
  let words = List.map (fun s -> String.sub s 3 (String.length s - 3)) (noted ()) in
  Alcotest.(check (list string)) "all of them, once"
    [ "text a"; "text b"; "text c"; "text d"; "text e" ]
    (List.sort compare words)

(* -- the end ---------------------------------------------------------------- *)

(* It gets the answers to what it had said before, then a Close frame. *)
let the_client_closes () =
  let check name payload answer =
    let note, noted = notes () in
    let run ~sleep ws =
      let rec go () =
        let message = Ws.receive ws in
        note (show message);
        match message with
        | None -> ()
        | Some message -> sleep 0.5; Ws.send ws message; go ()
      in
      go ();
      check_closed "after the end" ws (fun () -> Ws.send ws (Text "too late"));
      sleep 5.
    in
    connect run @@ fun c ->
    C.send c (frame Text "a" ^ frame Text "b" ^ frame Close payload ^ frame Text "after the end");
    c.sleep 2.;
    let ending = [ Frame (Text, "a"); Frame (Text, "b"); Frame (Close, answer) ] in
    check_seen (name ^ ": the answers") ending c;
    (* The client does not wait for what the function does afterwards. *)
    check_end name 1. ~over:6. c;
    check_seen (name ^ ": nothing follows") ending c;
    check_notes name [ "text a"; "text b"; "end" ] noted;
    check_troubles name [] c
  in
  check "without a code" "" "";
  check "with a code" (code 1001) (code 1001);
  check "with a code of its own" (code 4000 ^ "why") (code 4000)

(* The client does not wait long for a function that is busy, or that never
   receives. *)
let the_client_closes_while_the_function_is_busy () =
  let close_at = 10. in
  let check name ~ends ?over ~expected run =
    let note, noted = notes () in
    connect (run ~note) @@ fun c ->
    c.sleep close_at;
    C.send c (frame Text "a" ^ frame Close (code 1000));
    c.sleep (Limits.default.close +. 1.1);
    (match List.rev (seen c) with
     | Frame (Close, payload) :: _ when payload = code 1000 -> ()
     | _ -> Alcotest.failf "%s: %a" name Fmt.(Dump.list pp_seen) (seen c));
    check_end name ends ?over c;
    check_notes name expected noted;
    check_troubles name [] c
  in
  let after_a_while = close_at +. Limits.default.close in
  check "it is busy" ~ends:after_a_while ~over:20. ~expected:[ "text a"; "closed"; "end" ]
    (fun ~note ~sleep ws ->
      sleep 20.;
      note (show (Ws.receive ws));
      (try Ws.send ws (Text "late") with Ws.Closed _ -> note "closed");
      note (show (Ws.receive ws)));
  (* It ends with [Closed]. *)
  check "it only sends" ~ends:after_a_while ~expected:[] (fun ~note:_ ~sleep ws ->
    while true do Ws.send ws (Text "tick"); sleep 0.1 done);
  (* It returns without having seen the end. The first Close frame counts. *)
  check "it returns" ~ends:10.2 ~expected:[ "returns" ] (fun ~note ~sleep ws ->
    sleep 10.2;
    note "returns";
    Ws.close ~code:4000 ws);
  (* One that listens as well knows at once, when nothing else has come. *)
  connect
    (fun ~sleep ws ->
      Eio.Fiber.first
        (fun () -> Ws.iter ignore ws)
        (fun () -> while true do Ws.send ws (Text "tick"); sleep 0.1 done))
    (fun c ->
      c.sleep close_at;
      C.send c (frame Close "");
      ignore (C.await_closed c : float);
      Alcotest.(check (float 0.01)) "it listens and sends" close_at (Option.get c.shut_down_at))

let the_client_disappears () =
  let check name disappear =
    let note, noted = notes () in
    let run ~sleep:_ ws =
      Ws.iter (fun m -> note (show (Some m))) ws;
      match Ws.send ws (Text "too late") with
      | () -> note "sent"
      | exception Ws.Closed _ -> note "closed"
    in
    connect run @@ fun c ->
    c.sleep 1.;
    C.send c (frame Text "a" ^ first_part Text "b");
    c.sleep 5.;
    disappear c;
    check_time name 6. (C.await_closed c);
    check_seen (name ^ ": it is told nothing") [] c;
    check_notes name [ "text a"; "closed" ] noted;
    check_troubles name [] c
  in
  check "it leaves" C.leave;
  check "the connection breaks" C.break

let the_function_ends () =
  let check name ?troubles ~close finish =
    let run ~sleep ws =
      sleep 5.;
      Ws.send ws (Text "last");
      finish ws
    in
    let ending = [ Frame (Text, "last"); Frame (Close, close) ] in
    connect run (fun c ->
      c.sleep 6.;
      check_seen name ending c;
      Alcotest.(check (option (float 0.))) (name ^ ": it waits for the client") None c.shut_down_at;
      (* What crosses the Close frame of the server on the way is dropped. *)
      C.send c (frame Text "a" ^ frame Ping "" ^ frame Close close);
      check_end name 6. c;
      check_seen (name ^ ": nothing follows") ending c;
      check_troubles name (Option.to_list troubles) c);
    connect run (fun c ->
      check_end (name ^ ": the client says nothing") (5. +. Limits.default.close) c;
      check_seen name ending c)
  in
  check "it returns" ~close:(code 1000) ignore;
  let again ws = Ws.send ws (Text "again") in
  check "it goes on until it sees the end" ~close:(code 4000) (fun ws ->
    Ws.close ~code:4000 ws;
    again ws);
  check "two of its fibers do" ~close:(code 4000) (fun ws ->
    Ws.close ~code:4000 ws;
    Eio.Fiber.both (fun () -> again ws) (fun () -> again ws));
  let failure = Failure secret in
  check "it raises" ~close:(code 1011) ~troubles:(Printexc.to_string failure) (fun _ -> raise failure);
  let both ws =
    Eio.Exn.Multiple [ failure, Printexc.get_callstack 0; Ws.Closed ws, Printexc.get_callstack 0 ]
  in
  check "one of two fibers raises" ~close:(code 1011)
    ~troubles:
      "Multiple exceptions:\n- Kirin.Websocket.Closed (GET /)\n- Failure(\"secret-db-password\")"
    (fun ws -> raise (both ws))

(* A room that sends to its members one after another, say, and one of them has
   just left. That is no end of the connection whose function finds it. *)
let the_end_of_another_connection () =
  let other = ref None in
  (connect (fun ~sleep:_ ws -> other := Some ws; Ws.iter ignore ws) @@ fun c ->
   C.leave c;
   ignore (C.await_closed c : float));
  let run ~sleep:_ ws =
    Ws.iter (fun message -> Ws.send (Option.get !other) message) ws
  in
  connect run @@ fun c ->
  C.send c (frame Text "to everybody");
  c.sleep 1.;
  check_seen "the client learns that something went wrong" [ Frame (Close, code 1011) ] c;
  C.send c (frame Close (code 1011));
  ignore (C.await_closed c : float);
  check_troubles "and the log what" [ "Kirin.Websocket.Closed (GET /)" ] c

let the_server_stops () =
  let note, noted = notes () in
  let run ~sleep ws =
    Ws.iter (fun m -> note (show (Some m))) ws;
    note "end";
    sleep 5.;
    note "saved"
  in
  connect run @@ fun c ->
  C.send c (frame Text "a");
  c.sleep 10.;
  c.finish ();
  c.sleep 1.;
  check_seen "the client learns it" [ Frame (Close, code 1001) ] c;
  C.send c (frame Close (code 1001));
  c.sleep 1.;
  check_end "the function finishes" 11. ~over:15. c;
  check_notes "its work" [ "text a"; "end"; "saved" ] noted;
  check_troubles "a stop" [] c

(* A function that does not notice the end. *)
let time_after_the_end () =
  let check name disappear =
    let note, noted = notes () in
    let run ~sleep _ =
      match sleep 10_000. with
      | () -> note "finished"
      | exception (Eio.Cancel.Cancelled _ as exn) -> note "cancelled"; raise exn
    in
    connect ~ping_every:infinity run @@ fun c ->
    c.sleep 1000.;
    Alcotest.(check bool) (name ^ ": no limit before") false (C.is_closed c);
    disappear c;
    let over = C.await_closed c in
    check_notes name [ "cancelled" ] noted;
    check_time name (1000. +. Limits.default.handler) over;
    check_troubles name [] c
  in
  check "the client leaves" C.leave;
  let closes payload c = C.send c (frame Close payload); c.C.sleep 1.; C.leave c in
  check "the client closes" (closes "");
  check "the server stops" (fun c -> c.finish (); closes (code 1001) c);
  (* The end can come before the function has begun. *)
  let cancelled = ref false in
  let run ~sleep _ =
    try sleep 10_000. with Eio.Cancel.Cancelled _ as exn -> cancelled := true; raise exn
  in
  C.with_client (fun ~sleep -> serve (fun req -> Ws.upgrade req (run ~sleep)))
  @@ fun c ->
  C.send c (ask fields ^ frame Close "");
  C.leave c;
  check_time "the client has left at once" Limits.default.handler (C.await_closed c);
  Alcotest.(check bool) "cancelled as well" true !cancelled

(* A client that does not answer the Close frame of the server does not keep the
   connection until the function has returned. *)
let the_client_does_not_answer () =
  let run ~sleep _ = sleep 20. in
  connect run @@ fun c ->
  c.sleep 5.;
  c.finish ();
  c.sleep 1.;
  check_seen "the server says goodbye" [ Frame (Close, code 1001) ] c;
  c.sleep 5.;
  check_end "and waits a little for the answer" (5. +. Limits.default.close) ~over:20. c

(* A fiber in a switch of the application outlives the connection. It learns of
   the end, also when the server is not stopped but cancelled. *)
let fibers_that_stay () =
  let note, noted = notes () in
  let respond ~sw ~sleep =
    serve @@ fun req ->
    Ws.upgrade req (fun ws ->
      Eio.Fiber.fork ~sw (fun () ->
        note (show (Ws.receive ws));
        check_closed "after the end" ws (fun () -> Ws.send ws (Text "a"));
        Ws.close ws;
        note (show (Ws.receive ws)));
      sleep 10_000.)
  in
  (C.with_client_and_switch respond @@ fun c ->
   C.send c (ask fields);
   c.sleep 1.;
   c.cancel ();
   c.sleep 1.;
   check_notes "the fiber" [ "end"; "end" ] noted);
  (* Between the cancellation and the end of the last fiber, nothing is sent any
     more either. *)
  let connection = ref None in
  connect (fun ~sleep ws -> connection := Some ws; sleep 10_000.) @@ fun c ->
  c.sleep 1.;
  c.cancel ();
  Eio.Fiber.yield ();
  let ws = Option.get !connection in
  check_closed "cancelled just now" ws (fun () -> Ws.send ws (Text "a"));
  Ws.close ws;
  Alcotest.(check (option reject)) "no message either" None (Ws.receive ws)

(* Both sides end the connection at the same time. Each gets its Close frame. *)
let both_sides_close () =
  let check name ~close ends =
    List.iter
      (fun first ->
        connect listen @@ fun c ->
        c.sleep 5.;
        if first = `Server then ends c;
        C.send c (frame Close (code 1000));
        if first = `Client then ends c;
        c.sleep 1.;
        (match seen c with
         | [ Frame (Close, payload) ] when payload = code 1000 || payload = close -> ()
         | other -> Alcotest.failf "%s: %a" name Fmt.(Dump.list pp_seen) other);
        check_end name 5. c;
        check_troubles name [] c)
      [ `Client; `Server ]
  in
  check "the server stops" ~close:(code 1001) (fun c -> c.finish ())

(* -- pings ------------------------------------------------------------------ *)

(* What the server has sent up to now, which is forgotten. *)
let news c =
  let seen = seen c in
  Buffer.clear c.C.received;
  Buffer.add_string c.C.received "\r\n\r\n";
  seen

(* Any sign of life within the time between two pings will do. *)
let idle_connections () =
  let check name ?ping_every ~about sign =
    connect ?ping_every listen @@ fun c ->
    let pings = ref 0 in
    while c.now () < 900. do
      c.sleep 1.;
      if C.is_closed c then Alcotest.failf "%s: closed after %g seconds" name (c.now ());
      match news c with
      | [] -> ()
      | [ Frame (Ping, "") ] -> incr pings; sign c
      | other -> Alcotest.failf "%s: %a" name Fmt.(Dump.list pp_seen) other
    done;
    if !pings < about * 9 / 10 || !pings > about then
      Alcotest.failf "%s: %d pings in a quarter of an hour" name !pings
  in
  check "pongs" ~about:30 (fun c -> C.send c (frame Pong ""));
  check "messages" ~about:30 (fun c -> C.send c (frame Text "hello"));
  check "a slow answer" ~about:30 (fun c -> c.sleep 25.; C.send c (frame Pong ""));
  let begun = ref false in
  check "parts of one long message" ~about:30 (fun c ->
    C.send c (first_part (if !begun then Continuation else Text) "part");
    begun := true);
  check "every minute" ~ping_every:60. ~about:15 (fun c -> C.send c (frame Pong ""))

(* The last sign of life came at 100 seconds. *)
let silent_clients () =
  let check name ?ping_every ~earliest ~latest () =
    connect ?ping_every listen @@ fun c ->
    for _ = 1 to 50 do
      c.sleep 2.;
      C.send c (frame Pong "")
    done;
    let at = C.await_closed c in
    if at < earliest || at > latest then Alcotest.failf "%s: closed at %gs" name at;
    Alcotest.(check bool) (name ^ ": only pings were sent") true
      (List.for_all (( = ) (Frame (Ping, ""))) (seen c));
    check_troubles name [] c
  in
  (* Up to 30 seconds until the next ping, and 30 for its answer. *)
  check "every 30 seconds" ~earliest:130. ~latest:163. ();
  check "every 5 seconds" ~ping_every:5. ~earliest:105. ~latest:113. ()

(* The ping, and so its answer, waits behind a message that takes half a minute.
   That is no silence. *)
let slow_clients () =
  let run ~sleep ws = sleep 1.; Ws.send ws (Binary (String.make 300_000 'x')); Ws.iter ignore ws in
  connect ~ping_every:3. run @@ fun c ->
  c.sleep 0.5;
  C.take_only c 0;
  for _ = 1 to 29 do C.take c 10_000; c.sleep 1. done;
  Alcotest.(check bool) "open, and the message is not complete" false (C.is_closed c);
  Alcotest.(check int) "nothing else yet" 1 (List.length (seen c));
  C.take c max_int;
  c.sleep 1.;
  C.send c (frame Pong "");
  c.sleep 3.;
  Alcotest.(check bool) "open after an answer" false (C.is_closed c)

let no_pings () =
  connect ~ping_every:infinity listen @@ fun c ->
  c.sleep 1000.;
  Alcotest.(check bool) "open" false (C.is_closed c);
  check_seen "nothing was sent" [] c

(* The function neither sends nor receives. *)
let busy_functions () =
  connect (fun ~sleep _ -> sleep 1000.) @@ fun c ->
  for i = 1 to 30 do
    c.sleep 30.;
    C.send c (frame Ping (string_of_int i) ^ frame Pong "")
  done;
  c.sleep 1.;
  let pongs = List.filter (function Frame (Pong, _) -> true | _ -> false) (seen c) in
  Alcotest.check frames "every ping has its answer"
    (List.init 30 (fun i -> Frame (Pong, string_of_int (i + 1)))) pongs;
  Alcotest.(check bool) "open" false (C.is_closed c)

(* -- bounds ----------------------------------------------------------------- *)

let max_message = 10_000

(* What the server reads at most while the application takes nothing: the
   messages that wait, one more, and a full buffer. *)
let most_read = (2 * max_message) + Limits.default.head_size + 1000

(* The client sends without end to an application that is busy for a long time.
   The server does not hear the answers to its pings then, and has to know. *)
let busy_functions_and_talkative_clients () =
  let check name ~count payload =
    let got = ref 0 in
    let run ~sleep ws =
      sleep 500.;
      Ws.iter (fun m -> if show (Some m) = "binary " ^ payload then incr got) ws
    in
    connect ~max_message run @@ fun c ->
    c.sleep 1.;
    let before = c.bytes_read in
    let one = frame Binary payload in
    let piece = String.concat "" (List.init 100 (fun _ -> one)) in
    for _ = 1 to count / 100 do C.send c piece done;
    c.sleep 498.;
    let read = c.bytes_read - before in
    if read > most_read then Alcotest.failf "%s: the server has read %d bytes" name read;
    c.sleep 10.;
    Alcotest.(check int) (name ^ ": all of them arrive") count !got;
    Alcotest.(check bool) (name ^ ": open") false (C.is_closed c)
  in
  check "long messages" ~count:1_000 (String.make 5_000 'x');
  check "the longest" ~count:100 (String.make max_message 'x');
  (* Each takes more memory than its six bytes. *)
  check "empty messages" ~count:100_000 ""

(* What the application has taken makes room again. So the server still reads
   when it is busy after many messages. *)
let busy_after_many_messages () =
  let run ~sleep ws =
    for _ = 1 to 100 do ignore (Ws.receive ws : Ws.message option) done;
    sleep 20.
  in
  connect ~max_message run @@ fun c ->
  for _ = 1 to 100 do C.send c (frame Binary (String.make 5_000 'x')); c.sleep 0.01 done;
  C.send c (frame Text "a" ^ frame Text "b" ^ frame Text "c" ^ frame Ping "still there?");
  c.sleep 1.;
  check_seen "the answer" [ Frame (Pong, "still there?") ] c

(* A client that sends pings and takes no answers. Only the last one needs an
   answer, so nothing piles up. *)
let a_flood_of_pings () =
  connect listen @@ fun c ->
  c.sleep 1.;
  C.take_only c 0;
  let count = 50_000 in
  for i = 1 to count do C.send c (frame Ping (string_of_int i)) done;
  c.sleep 1.;
  C.take c max_int;
  c.sleep 1.;
  check_seen "the first, which was on its way, and the last"
    [ Frame (Pong, "1"); Frame (Pong, string_of_int count) ] c

(* All of them arrive at once. The other connections of the domain do not wait
   until they are done. *)
let turns_for_others () =
  let count = 10_000 in
  let turns = ref 0 and finished = ref false in
  let run ~sleep:_ ws =
    Eio.Fiber.first
      (fun () -> Ws.iter ignore ws; finished := true)
      (fun () -> while true do Eio.Fiber.yield (); incr turns done)
  in
  connect run @@ fun c ->
  C.send c (String.concat "" (List.init count (fun _ -> frame Pong ""))
            ^ frame Close "");
  ignore (C.await_closed c : float);
  Alcotest.(check bool) "the end was seen" true !finished;
  if !turns < count then Alcotest.failf "%d turns during %d frames" !turns count

let too_much_or_malformed () =
  let check name expected wire =
    let note, noted = notes () in
    let run ~sleep:_ ws =
      Ws.iter (fun m -> note (show (Some m))) ws;
      note "end"
    in
    connect ~max_message run @@ fun c ->
    C.send c (frame Text "before" ^ wire ^ frame Text "after");
    check_end name 0. c;
    (match seen c with
     | [ Frame (Close, payload) ] when String.length payload >= 2 ->
       Alcotest.(check int) name expected (String.get_uint16_be payload 0);
       let reason = String.sub payload 2 (String.length payload - 2) in
       Alcotest.(check bool) (name ^ ": it says why") true
         (reason <> "" && String.is_valid_utf_8 reason)
     | other -> Alcotest.failf "%s: %a" name Fmt.(Dump.list pp_seen) other);
    check_notes name [ "text before"; "end" ] noted;
    check_troubles name [] c
  in
  let long = String.make max_message 'x' in
  check "too long" 1009 (frame Text (long ^ "x"));
  check "too long, and most of it is still to come" 1009
    (String.sub (frame Binary (String.make 1_000_000 'x')) 0 20);
  check "a little too long, and most of it is still to come" 1009
    (String.sub (frame Binary (String.make (max_message + 5_000) 'x')) 0 20);
  check "too long in parts" 1009 (first_part Text long ^ frame Continuation "x");
  check "not masked" 1002 (frame ~masked:false Text "a");
  check "a reserved bit" 1002 (frame ~bits:0xc0 Text "a");
  check "an unknown opcode" 1002 (raw_frame 3 "a");
  check "an unknown control opcode" 1002 (raw_frame 11 "a");
  check "a ping in parts" 1002 (first_part Ping "a");
  check "a long ping" 1002 (frame Ping (String.make 126 'a'));
  check "the end of nothing" 1002 (frame Continuation "a");
  check "a message inside a message" 1002 (first_part Text "a" ^ frame Text "b");
  check "text that is not UTF-8" 1007 (frame Text "\xff");
  check "text that ends inside a character" 1007 (frame Text "\xec\x95");
  check "a Close frame with half a code" 1002 (frame Close "\x03");
  check "a code that nobody may send" 1002 (frame Close (code 1005));
  check "a reason that is not UTF-8" 1007 (frame Close (code 1000 ^ "\xff"))

(* -- sending ---------------------------------------------------------------- *)


(* A client that takes 50 KB every second. *)
let take_slowly c =
  while not (C.is_closed c) do
    C.take c 50_000;
    c.sleep 1.
  done

let sends_do_not_mix () =
  let part c = String.make 200_000 c in
  let run ~sleep:_ ws =
    Eio.Fiber.both
      (fun () -> for _ = 1 to 3 do Ws.send ws (Text (part 'a')) done)
      (fun () -> for _ = 1 to 3 do Ws.send ws (Binary (part 'b')) done)
  in
  connect ~ping_every:infinity run @@ fun c ->
  c.sleep 0.1;
  C.take_only c 0;
  take_slowly c;
  let texts, others = List.partition (( = ) (Frame (Text, part 'a'))) (seen c) in
  Alcotest.(check int) "three texts" 3 (List.length texts);
  let b = Frame (Binary, part 'b') in
  Alcotest.check frames "and three others" [ b; b; b; Frame (Close, code 1000) ] others

(* The Close frame waits for the message that another fiber is sending. What a
   third one wants to send afterwards may not follow it. *)
let closing_during_a_send () =
  let check name ~close ends =
    let note, noted = notes () in
    let run ~sleep ws =
      sleep 1.;
      Eio.Fiber.all
        [ (fun () -> Ws.send ws (Binary big); note "sent");
          (fun () -> sleep 1.; ends ws);
          (fun () -> sleep 2.; try Ws.send ws (Text "too late") with Ws.Closed _ -> note "closed") ]
    in
    connect run @@ fun c ->
    c.sleep 0.1;
    C.take_only c 0;
    c.sleep 2.4;
    if name = "the server stops" then c.finish ();
    take_slowly c;
    check_seen name [ Frame (Binary, big); Frame (Close, close) ] c;
    check_notes name [ "closed"; "sent" ] noted;
    check_troubles name [] c
  in
  check "the function closes" ~close:(code 4000 ^ "why") (Ws.close ~code:4000 ~reason:"why");
  check "the server stops" ~close:(code 1001) ignore

let closing () =
  let check name expected close =
    connect (fun ~sleep:_ ws -> close ws; Alcotest.(check (option reject)) name None (Ws.receive ws))
    @@ fun c ->
    c.sleep 1.;
    check_seen name [ Frame (Close, expected) ] c
  in
  (* What had arrived before can still be read. *)
  let note, noted = notes () in
  (connect (fun ~sleep ws ->
     sleep 1.;
     Ws.close ws;
     for _ = 1 to 3 do note (show (Ws.receive ws)) done)
   @@ fun c ->
   C.send c (frame Text "a" ^ frame Text "b");
   c.sleep 0.5;
   c.sleep 1.;
   check_notes "messages from before" [ "text a"; "text b"; "end" ] noted);
  check "a normal end" (code 1000) Ws.close;
  check "with a reason" (code 4321 ^ "why") (Ws.close ~code:4321 ~reason:"why");
  check "twice" (code 3000) (fun ws -> Ws.close ~code:3000 ws; Ws.close ~code:4000 ws);
  let reason n = String.concat "" (List.init n (fun _ -> "\xec\x95\x88")) in
  check "a long reason" (code 1000 ^ String.make 123 'x') (Ws.close ~reason:(String.make 200 'x'));
  check "a long reason in Korean" (code 1000 ^ reason 41) (Ws.close ~reason:(reason 100));
  check "a long reason with half a character at the limit" (code 1000 ^ "ab" ^ reason 40)
    (Ws.close ~reason:("ab" ^ reason 100));
  check "a reason that is not UTF-8" (code 1000 ^ "ab") (Ws.close ~reason:"ab\xffcd");
  connect
    (fun ~sleep:_ ws ->
      List.iter
        (fun code ->
          match Ws.close ~code ws with
          | () -> Alcotest.failf "the code %d" code
          | exception Invalid_argument _ -> ())
        [ 0; 999; 1005; 1006; 1015; 5000; -1; 70_000 ];
      Ws.send ws (Text "still open"))
  @@ fun c ->
  c.sleep 1.;
  check_seen "codes that may not be sent" [ Frame (Text, "still open"); Frame (Close, code 1000) ] c

let text_that_is_not_utf_8 () =
  let run ~sleep:_ ws =
    Alcotest.check_raises "refused" (Invalid_argument "Websocket.send: the text is not UTF-8")
      (fun () -> Ws.send ws (Text "\xff"));
    Ws.send ws (Binary "\xff")
  in
  connect run @@ fun c ->
  c.sleep 1.;
  check_seen "nothing was sent" [ Frame (Binary, "\xff"); Frame (Close, code 1000) ] c

(* The function does not wait for the end of the first message, nor for the turn
   of the second. *)
let sends_that_are_given_up () =
  let note, noted = notes () in
  let run ~sleep ws =
    let for_a_second name message =
      Eio.Fiber.first (fun () -> Ws.send ws message; note (name ^ " sent")) (fun () -> sleep 1.);
      note (name ^ " over")
    in
    sleep 1.;
    for_a_second "first" (Binary big);
    for_a_second "second" (Text "nobody gets this");
    Ws.send ws (Text "third");
    note "third sent"
  in
  connect run @@ fun c ->
  c.sleep 0.1;
  C.take_only c 1000;
  c.sleep 5.;
  check_notes "the function goes on" [ "first over"; "second over" ] noted;
  take_slowly c;
  check_seen "the client"
    [ Frame (Binary, big); Frame (Text, "third"); Frame (Close, code 1000) ] c;
  check_notes "the function" [ "first over"; "second over"; "third sent" ] noted;
  check_troubles "nothing is wrong" [] c

(* One fiber is in the middle of a message, and two wait for their turn. All of
   them learn of the end. *)
let the_end_while_several_send () =
  let check name ends =
    let note, noted = notes () in
    let run ~sleep ws =
      let send text () =
        match Ws.send ws (Text text) with
        | () -> note "sent"
        | exception Ws.Closed _ -> note "closed"
      in
      sleep 1.;
      Eio.Fiber.all [ send big; send "a"; send "b" ];
      note "goes on"
    in
    connect run @@ fun c ->
    c.sleep 0.1;
    C.take_only c 1000;
    c.sleep 2.;
    ends c;
    c.sleep 1.;
    check_notes name [ "closed"; "closed"; "closed"; "goes on" ] noted
  in
  check "the client leaves" C.leave;
  check "the connection breaks" C.break

(* A function that listens, and sends all the time. When the client ends the
   connection, the part that sends is cancelled, wherever it is. *)
let cancelled_while_it_sends () =
  let check ?(size = 10) name ~close_at =
    let sent = ref 0 in
    let run ~sleep:_ ws =
      Eio.Fiber.first
        (fun () -> Ws.iter ignore ws)
        (fun () ->
          while true do
            Ws.send ws (Binary (String.make size 'x'));
            incr sent;
            Eio.Fiber.yield ()
          done)
    in
    connect run @@ fun c ->
    C.take_only c 1000;
    for _ = 1 to close_at do Eio.Fiber.yield () done;
    C.send c (frame Close (code 1000));
    while not (C.is_closed c) do C.take c 50_000; c.sleep 0.1 done;
    match List.rev (seen c) with
    | Frame (Close, payload) :: messages when payload = code 1000 ->
      List.iter
        (fun message ->
          Alcotest.check (Alcotest.testable pp_seen ( = )) name
            (Frame (Binary, String.make size 'x')) message)
        messages;
      check_troubles name [] c
    | _ -> Alcotest.failf "%s, after %d yields: no Close frame at the end" name close_at
  in
  for close_at = 1 to 60 do
    check "short messages" ~close_at;
    check "long messages" ~size:200_000 ~close_at
  done

(* The fiber that has closed the connection may be cancelled at once. *)
let a_close_that_is_given_up () =
  let note, noted = notes () in
  let run ~sleep ws =
    sleep 1.;
    Eio.Fiber.first
      (fun () -> Ws.send ws (Binary big))
      (fun () -> sleep 1.; Ws.close ~code:4000 ws; note "closed");
    note (show (Ws.receive ws))
  in
  connect run @@ fun c ->
  c.sleep 0.1;
  C.take_only c 1000;
  c.sleep 2.;
  check_notes "it does not wait for the client" [ "closed"; "end" ] noted;
  take_slowly c;
  check_seen "the client" [ Frame (Binary, big); Frame (Close, code 4000) ] c

let another_domain () =
  let run ~sleep:_ ws =
    let refused name use =
      Alcotest.(check string) name
        (Printf.sprintf "Websocket.%s: the connection belongs to another domain" name)
        (Domain.join
           (Domain.spawn (fun () ->
              match use () with () -> "accepted" | exception Invalid_argument why -> why)))
    in
    refused "send" (fun () -> Ws.send ws (Text "a"));
    refused "receive" (fun () -> ignore (Ws.receive ws : Ws.message option));
    refused "close" (fun () -> Ws.close ws);
    Ws.send ws (Text "still open")
  in
  connect run @@ fun c ->
  c.sleep 1.;
  check_seen "nothing has happened" [ Frame (Text, "still open"); Frame (Close, code 1000) ] c;
  check_troubles "nothing is wrong" [] c

let clients_that_take_nothing () =
  let note, noted = notes () in
  let run ~sleep ws =
    sleep 1.;
    try Ws.send ws (Binary big) with Ws.Closed _ as exn -> note "closed"; raise exn
  in
  connect ~ping_every:infinity run @@ fun c ->
  c.sleep 0.1;
  C.take_only c 1000;
  check_end "after the limit" (1. +. Limits.default.write) c;
  check_notes "the function" [ "closed" ] noted;
  (* The function has ended normally. The log says what was wrong. *)
  check_troubles "stalled" [ "the client took no data for too long" ] c

(* -- a room ----------------------------------------------------------------- *)

(* The example of {!Kirin.Hub}. *)
let chat room req =
  Ws.upgrade req (fun ws ->
    let messages = Kirin.Hub.subscribe room in
    let rec pass_on () =
      match Kirin.Hub.next messages with
      | Message text -> Ws.send ws (Text text); pass_on ()
      | Missed _ -> Ws.close ~code:1008 ~reason:"too slow" ws
      | Closed -> ()
    in
    Eio.Fiber.first pass_on (fun () ->
      Ws.iter (function Text text -> Kirin.Hub.publish room text | Binary _ -> ()) ws))

(* Whatever the others in a room do, the two who stay get every message. *)
let a_room () =
  let room = Kirin.Hub.create ~keep:100 () in
  C.with_clients (fun ~sw:_ ~sleep:_ -> serve (chat room))
  @@ fun connect ->
  let enter () =
    let c = connect () in
    C.send c (ask fields);
    c
  in
  let talks = enter () and listens = enter () in
  let closes = enter () and breaks = enter () and is_slow = enter () and sleeps = enter () in
  talks.sleep 1.;
  C.take_only is_slow 0;
  C.take_only sleeps 0;
  let words = List.init 1000 (fun i -> string_of_int i ^ String.make 1000 'x') in
  let texts = List.map (fun word -> Frame (Text, word)) words in
  List.iteri
    (fun i word ->
      if i = 300 then C.send closes (frame Close (code 1000));
      if i = 500 then C.break breaks;
      if i = 700 then C.take is_slow max_int;
      talks.sleep 0.005;
      C.send talks (frame Text word);
      talks.sleep 0.005)
    words;
  check_seen "the one who talks" texts talks;
  check_seen "the one who listens" texts listens;
  check_seen "the one who closes"
    (List.filteri (fun i _ -> i < 300) texts @ [ Frame (Close, code 1000) ])
    closes;
  check_seen "the one who is slow" [ List.hd texts; Frame (Close, code 1008 ^ "too slow") ] is_slow;
  check_end "the one who takes nothing" (1. +. Limits.default.write) sleeps

let tests =
  [
    ( "handshake",
      [
        Alcotest.test_case "the example of the RFC" `Quick the_example_of_the_rfc;
        Alcotest.test_case "accepted requests" `Quick accepted_requests;
        Alcotest.test_case "refused requests" `Quick refused_requests;
        Alcotest.test_case "pages" `Quick pages;
        Alcotest.test_case "subprotocols" `Quick subprotocols;
        Alcotest.test_case "misuse" `Quick misuse;
      ] );
    ( "messages",
      [
        Alcotest.test_case "cut anywhere" `Quick messages;
        Alcotest.test_case "lengths" `Quick lengths;
        Alcotest.test_case "one after another" `Quick one_after_another;
        Alcotest.test_case "several receivers" `Quick several_receivers;
      ] );
    ( "the end",
      [
        Alcotest.test_case "the client closes" `Quick the_client_closes;
        Alcotest.test_case "the client closes while the function is busy" `Quick
          the_client_closes_while_the_function_is_busy;
        Alcotest.test_case "the client disappears" `Quick the_client_disappears;
        Alcotest.test_case "the function ends" `Quick the_function_ends;
        Alcotest.test_case "the end of another connection" `Quick the_end_of_another_connection;
        Alcotest.test_case "the server stops" `Quick the_server_stops;
        Alcotest.test_case "both sides close" `Quick both_sides_close;
        Alcotest.test_case "the client does not answer" `Quick the_client_does_not_answer;
        Alcotest.test_case "fibers that stay" `Quick fibers_that_stay;
        Alcotest.test_case "time after the end" `Quick time_after_the_end;
      ] );
    ( "pings",
      [
        Alcotest.test_case "idle connections" `Quick idle_connections;
        Alcotest.test_case "silent clients" `Quick silent_clients;
        Alcotest.test_case "slow clients" `Quick slow_clients;
        Alcotest.test_case "no pings" `Quick no_pings;
        Alcotest.test_case "busy functions" `Quick busy_functions;
      ] );
    ( "bounds",
      [
        Alcotest.test_case "busy functions and talkative clients" `Quick
          busy_functions_and_talkative_clients;
        Alcotest.test_case "busy after many messages" `Quick busy_after_many_messages;
        Alcotest.test_case "a flood of pings" `Quick a_flood_of_pings;
        Alcotest.test_case "turns for others" `Quick turns_for_others;
        Alcotest.test_case "too much or malformed" `Quick too_much_or_malformed;
      ] );
    ( "sending",
      [
        Alcotest.test_case "messages of two fibers" `Quick sends_do_not_mix;
        Alcotest.test_case "closing during a send" `Quick closing_during_a_send;
        Alcotest.test_case "closing" `Quick closing;
        Alcotest.test_case "text that is not UTF-8" `Quick text_that_is_not_utf_8;
        Alcotest.test_case "sends that are given up" `Quick sends_that_are_given_up;
        Alcotest.test_case "the end while several send" `Quick the_end_while_several_send;
        Alcotest.test_case "cancelled while it sends" `Quick cancelled_while_it_sends;
        Alcotest.test_case "a close that is given up" `Quick a_close_that_is_given_up;
        Alcotest.test_case "another domain" `Quick another_domain;
        Alcotest.test_case "clients that take nothing" `Quick clients_that_take_nothing;
      ] );
    "several clients", [ Alcotest.test_case "a room" `Quick a_room ];
  ]

let () =
  Kirin.Logger.configure ~min_level:Kirin.Logger.Error ();
  Alcotest.run "websocket" tests
