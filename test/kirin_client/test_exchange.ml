(* What goes over a connection, and what the client makes of what comes back. *)

open Scripted_server

let limits = Client.Limits.default

(* {1 Requests} *)

let sends name call expected =
  run (always (response "")) @@ fun client server ->
  (match call client with
   | Ok (_ : string Client.response) -> ()
   | Error e -> Alcotest.failf "%s: %s" name (Client.Error.to_string e));
  Alcotest.(check string) name expected (sent (first_connection server))

let lines l = String.concat "\r\n" l ^ "\r\n\r\n"

let requests () =
  sends "a GET"
    (fun client -> Client.get client "http://server.test/a?b=c#d")
    (lines [ "GET /a?b=c HTTP/1.1"; "Host: server.test"; "User-Agent: kirin" ]);
  sends "with fields of its own"
    (fun client ->
      Client.get client "http://server.test:8080"
        ~query:[ "q", "a b&c"; "\xc3\xa9", "" ]
        ~headers:[ "Accept", "text/plain"; "user-agent", "me" ])
    (lines
       [
         "GET /?q=a%20b%26c&%C3%A9= HTTP/1.1"; "Host: server.test:8080"; "Accept: text/plain";
         "user-agent: me";
       ]);
  sends "to an address"
    (fun client -> Client.get client "http://[2001:DB8::1]:81/")
    (lines [ "GET / HTTP/1.1"; "Host: [2001:db8::1]:81"; "User-Agent: kirin" ]);
  sends "JSON"
    (fun client -> Client.post client url ~body:(Client.json (`Assoc [ "a", `Int 1 ])))
    (lines
       [
         "POST / HTTP/1.1"; "Host: server.test"; "Content-Type: application/json";
         "User-Agent: kirin"; "Content-Length: 7";
       ]
     ^ {|{"a":1}|});
  sends "a form"
    (fun client -> Client.post client url ~body:(Client.form [ "a", "1+1"; "b", "\xc3\xa9" ]))
    (lines
       [
         "POST / HTTP/1.1"; "Host: server.test"; "Content-Type: application/x-www-form-urlencoded";
         "User-Agent: kirin"; "Content-Length: 16";
       ]
     ^ "a=1%2B1&b=%C3%A9");
  sends "another type of content"
    (fun client ->
      Client.request client `PUT url
        ~headers:[ "content-type", "text/csv" ]
        ~body:{ content_type = "text/plain"; bytes = "a,b" })
    (lines
       [
         "PUT / HTTP/1.1"; "Host: server.test"; "content-type: text/csv"; "User-Agent: kirin";
         "Content-Length: 3";
       ]
     ^ "a,b");
  sends "a POST without a body"
    (fun client -> Client.request client `POST url)
    (lines [ "POST / HTTP/1.1"; "Host: server.test"; "User-Agent: kirin"; "Content-Length: 0" ]);
  sends "a method of its own"
    (fun client -> Client.request client (`Other "PROPFIND") url)
    (lines [ "PROPFIND / HTTP/1.1"; "Host: server.test"; "User-Agent: kirin" ])

(* Longer than what is sent at a time. *)
let long_request () =
  let bytes = String.init 200_000 (fun i -> Char.chr (i mod 251)) in
  let received = ref "" in
  let script =
    serve (fun c request ->
      received := request.body;
      respond c "")
  in
  run script @@ fun client _ ->
  check_outcome "the answer" (Ok (200, ""))
    (Client.post client url ~body:{ content_type = "a/b"; bytes });
  Alcotest.(check bool) "all of it has arrived" true (!received = bytes)

let refused () =
  run (always (response "")) @@ fun client server ->
  let check name reason result = check_outcome name (failed ~sent:false reason) result in
  let field name value = Client.get client url ~headers:[ "Accept", "a/b"; name, value ] in
  check "a line break in a value" (Bad_header "X-A") (field "X-A" "a\r\nX-B: b");
  check "a bare line feed" (Bad_header "X-A") (field "X-A" "a\nb");
  check "a NUL" (Bad_header "X-A") (field "X-A" "a\x00");
  check "a blank in a name" (Bad_header "X A") (field "X A" "a");
  check "a line break in a name" (Bad_header "X:a\r\nY") (field "X:a\r\nY" "a");
  check "no name" (Bad_header "") (field "" "a");
  List.iter
    (fun name -> check name (Bad_header name) (field name "a"))
    [ "Host"; "content-length"; "Transfer-Encoding"; "CONNECTION" ];
  check "a line break in the type" (Bad_header "Content-Type")
    (Client.post client url ~body:{ content_type = "a/b\r\nX-A: b"; bytes = "" });
  List.iter
    (fun meth -> check (Http.Method.to_string meth) Bad_method (Client.request client meth url))
    [ `CONNECT; `Other "CONNECT"; `Other "GET / HTTP/1.1\r\nA:"; `Other "" ];
  check "a line break in the URL"
    (Bad_url (Bad_character { at = 19 }))
    (Client.get client "http://server.test/\r\nA: b");
  check "a password in the URL" (Bad_url User_info) (Client.get client "http://a:b@server.test/");
  check_int "nobody was asked" 0 (count server)

(* {1 Responses} *)

(* The connection ends after [text]. *)
let answers text c =
  ignore (read_request c);
  send c text;
  finish c

(* The same, one byte at a time. *)
let answers_slowly text c =
  ignore (read_request c);
  String.iter
    (fun byte ->
      send c (String.make 1 byte);
      settle ())
    text;
  finish c

let chunked = "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n"

let bodies () =
  List.iter
    (fun (name, meth, text, expected) ->
      List.iter
        (fun script ->
          run script @@ fun client _ ->
          check_outcome name (Ok expected) (Client.request client meth url))
        [ answers text; answers_slowly text ])
    [
      "by length", `GET, "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nhello", (200, "hello");
      "in chunks", `GET, chunked ^ "3;a=b\r\nhel\r\n02\r\nlo\r\n0\r\nX: y\r\n\r\n", (200, "hello");
      "until the connection ends", `GET, "HTTP/1.1 200 OK\r\n\r\nhello", (200, "hello");
      "of HTTP/1.0", `GET, "HTTP/1.0 200 OK\r\n\r\nhello", (200, "hello");
      "of an error", `POST, "HTTP/1.1 500 No\r\nContent-Length: 2\r\n\r\nno", (500, "no");
      "of a HEAD", `HEAD, "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\n", (200, "");
      "of 204", `GET, "HTTP/1.1 204 No Content\r\n\r\n", (204, "");
      "of 304", `GET, "HTTP/1.1 304 Not Modified\r\nContent-Length: 5\r\n\r\n", (304, "");
      ( "after interim responses", `GET,
        "HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 103 Early Hints\r\nLink: a\r\n\r\n\
         HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nhello",
        (200, "hello") );
      "without a reason", `GET, "HTTP/1.1 299\r\nContent-Length: 0\r\n\r\n", (299, "");
    ]

let the_rest_of_a_response () =
  let text = response ~headers:[ "X-A", "1"; "x-a", "2" ] "" in
  run (answers text) @@ fun client _ ->
  match Client.get client "http://SERVER.test/a" ~query:[ "b", "c" ] with
  | Error e -> Alcotest.fail (Client.Error.to_string e)
  | Ok response ->
    Alcotest.(check (list string)) "header fields" [ "1"; "2" ]
      (Http.Header.get_multi response.headers "X-A");
    Alcotest.(check string) "where it came from" "http://server.test/a?b=c"
      (Client.Url.to_string response.url)

let unreadable () =
  List.iter
    (fun (name, text, reason) ->
      run (answers text) @@ fun client server ->
      check_outcome name (failed reason) (Client.get client url);
      settle ();
      check_int (name ^ ": the connection is closed") 0 (count_open server))
    Client.Error.
      [
        "nothing", "", Connection_lost;
        "a part of the head", "HTTP/1.1 200 OK\r\nContent-Le", Connection_lost;
        "a part of the body", "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nhell", Connection_lost;
        "a part of a chunk", chunked ^ "5\r\nhell", Connection_lost;
        "no last chunk", chunked ^ "5\r\nhello\r\n", Connection_lost;
        "only an interim response", "HTTP/1.1 100 Continue\r\n\r\n", Connection_lost;
        ( "two lengths", "HTTP/1.1 200 OK\r\nContent-Length: 5\r\nContent-Length: 5\r\n\r\nhello",
          Bad_response (Framing Bad_length) );
        ( "a length next to chunks",
          "HTTP/1.1 200 OK\r\nContent-Length: 5\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\n",
          Bad_response (Framing Bad_coding) );
        ( "a coding that nobody has asked for",
          "HTTP/1.1 200 OK\r\nTransfer-Encoding: gzip, chunked\r\n\r\n",
          Bad_response (Framing Unsupported_coding) );
        "a folded field", "HTTP/1.1 200 OK\r\nA: b\r\n c\r\n\r\n", Bad_response (Head Bad_field);
        "HTTP/2", "HTTP/2.0 200 OK\r\n\r\n", Bad_response (Head Unsupported_version);
        "no HTTP", "220 mail.test ESMTP\r\n\r\n", Bad_response (Head Bad_status_line);
        "an endless head", "HTTP/1.1 200 OK\r\nA: " ^ String.make 70_000 'a', Bad_response (Head Too_long);
        "an upgrade", "HTTP/1.1 101 Switching\r\nUpgrade: x\r\n\r\n", Bad_response Upgrade;
        "a chunk without a size", chunked ^ "x\r\n", Bad_response Chunk;
      ]

(* Without a length, only the way in which the connection ends says whether the body is
   complete. *)
let cut_or_closed () =
  let script ending c =
    ignore (read_request c);
    send c "HTTP/1.1 200 OK\r\n\r\nhello";
    c.sleep 1.;
    ending c
  in
  run (script finish) (fun client _ ->
    check_outcome "closed" (Ok (200, "hello")) (Client.get client url));
  run (script reset) (fun client _ ->
    check_outcome "cut" (failed Connection_lost) (Client.get client url))

let sizes () =
  let limits = { limits with body_size = 5 } in
  let check name text expected =
    run ~limits (answers text) @@ fun client _ -> check_outcome name expected (Client.get client url)
  in
  let too_large = failed (Too_large { limit = 5 }) in
  check "as long as allowed" (response "hello") (Ok (200, "hello"));
  check "too long" (response "hello ") too_large;
  check "chunks, as long as allowed" (chunked ^ "5\r\nhello\r\n0\r\n\r\n") (Ok (200, "hello"));
  check "chunks, too long" (chunked ^ "5\r\nhello\r\n1\r\n \r\n0\r\n\r\n") too_large;
  check "until the end, as long as allowed" "HTTP/1.1 200 OK\r\n\r\nhello" (Ok (200, "hello"));
  check "until the end, too long" "HTTP/1.1 200 OK\r\n\r\nhello " too_large

(* The head has bounds that a program cannot change. *)
let long_heads () =
  let check name text expected =
    run (answers text) @@ fun client _ -> check_outcome name expected (Client.get client url)
  in
  let start = "HTTP/1.1 200 OK\r\nContent-Length: 0\r\n" in
  let of_length n =
    let without = String.length (start ^ "A: \r\n\r\n") in
    start ^ "A: " ^ String.make (n - without) 'a' ^ "\r\n\r\n"
  in
  let with_fields n = start ^ String.concat "" (List.init (n - 1) (fun _ -> "A: b\r\n")) ^ "\r\n" in
  check "64 KiB" (of_length 65_536) (Ok (200, ""));
  check "a byte more" (of_length 65_537) (failed (Bad_response (Head Too_long)));
  check "100 fields" (with_fields 100) (Ok (200, ""));
  check "one more" (with_fields 101) (failed (Bad_response (Head Too_many_fields)))

(* {1 While the body arrives} *)

let with_body client fn =
  Client.with_response client `GET url (fun (response : Client.Body.t Client.response) ->
    fn response.body)

let check_result value name expected result =
  Alcotest.check (Alcotest.result value error) name expected result

(* A megabyte goes through a body of which five bytes may be kept. *)
let streams () =
  let limits = { limits with body_size = 5 } in
  let long = String.make 1_000_000 'x' in
  run ~limits (answers (response long)) @@ fun client _ ->
  let length = ref 0 in
  let read body =
    let buffer = Cstruct.create 10_000 in
    let rec go () =
      match Eio.Flow.single_read (Client.Body.source body) buffer with
      | n ->
        length := !length + n;
        go ()
      | exception End_of_file -> ()
    in
    go ()
  in
  check_result Alcotest.unit "it is read" (Ok ()) (with_body client read);
  check_int "all of it" 1_000_000 !length;
  check_result Alcotest.string "but not kept" (failed (Too_large { limit = 5 }))
    (with_body client Client.Body.to_string)

(* One reads a part, and another one the rest. *)
let turns () =
  let read n body = Eio.Buf_read.(take n (of_flow (Client.Body.source body) ~initial_size:n ~max_size:n)) in
  run (always (response "hello")) @@ fun client _ ->
  check_result Alcotest.(pair string string) "a source after another one" (Ok ("he", "llo"))
    (with_body client (fun body ->
       let first = read 2 body in
       first, Eio.Flow.read_all (Client.Body.source body)));
  check_result Alcotest.(pair string string) "a source after to_string" (Ok ("hello", "hello"))
    (with_body client (fun body ->
       let whole = Client.Body.to_string body in
       whole, Eio.Flow.read_all (Client.Body.source body)));
  check_result Alcotest.string "not all of it after a source" (Ok "refused")
    (with_body client (fun body ->
       ignore (read 2 body : string);
       try Client.Body.to_string body with Invalid_argument _ -> "refused"))

(* A body fails while the function of the program reads it. *)
let failures_inside () =
  let short = "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nhell" in
  run (answers short) (fun client _ ->
    check_result Alcotest.string "through to_string" (failed Connection_lost)
      (with_body client Client.Body.to_string));
  run (answers short) (fun client _ ->
    check_result Alcotest.string "through a source" (failed Connection_lost)
      (with_body client (fun body -> Eio.Flow.read_all (Client.Body.source body))));
  run (answers short) (fun client _ ->
    check_result Alcotest.string "the function makes the best of it" (Ok "nothing")
      (with_body client (fun body ->
         try Client.Body.to_string body with Client.Error.Failed _ -> "nothing")));
  run (answers short) (fun client server ->
    Alcotest.check_raises "an exception of its own" Exit (fun () ->
      ignore (with_body client (fun _ -> raise Exit)));
    settle ();
    check_int "the connection is closed" 0 (count_open server))

(* The inner request has nothing to do with the failure of the outer one. *)
let failure_of_another_response () =
  let short = "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nhell" in
  run (in_turn [ answers short; answers (response "inner") ]) @@ fun client _ ->
  let inner_returned = ref false in
  let result =
    with_body client (fun outer ->
      let result = with_body client (fun _inner -> Client.Body.to_string outer) in
      inner_returned := true;
      result)
  in
  Alcotest.(check bool) "it goes past the inner one" false !inner_returned;
  check_result
    Alcotest.(result string error)
    "and ends the outer one" (failed Connection_lost) result

let after_the_function () =
  let check when_ script =
    run script @@ fun client _ ->
    match with_body client Fun.id with
    | Error e -> Alcotest.fail (Client.Error.to_string e)
    | Ok body ->
      let refuses name read =
        match read () with
        | exception Invalid_argument _ -> ()
        | (_ : string) -> Alcotest.failf "%s, %s: it reads what is not its own" when_ name
      in
      refuses "to_string" (fun () -> Client.Body.to_string body);
      refuses "source" (fun () -> Eio.Flow.read_all (Client.Body.source body))
  in
  check "all of it was there" (always (response "hello"));
  check "a part was there" (serve (fun c _ -> send c "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nhe"))

(* The server says no before it has read everything, and never reads the rest. *)
let early_response () =
  let early c =
    take_only c 1000;
    ignore (Eio.Buf_read.line c.reader : string);
    respond c ~status:"413 Too Large" "no"
  in
  run (in_turn [ early; always (response "hello") ]) @@ fun client server ->
  let bytes = String.make 1_000_000 'x' in
  check_outcome "the answer is there" (Ok (413, "no"))
    (Client.post client url ~body:{ content_type = "a/b"; bytes });
  check_seconds "at once" 0. (server.now ());
  let first = first_connection server in
  check_seconds "the connection is closed" 0. (await_closed first);
  Alcotest.(check (option (float 0.))) "without a goodbye inside of a request" None first.goodbye_at;
  check_outcome "the next request" (Ok (200, "hello")) (Client.get client url);
  check_int "uses another one" 2 (count server)

let tests =
  [
    Alcotest.test_case "requests" `Quick requests;
    Alcotest.test_case "a long request" `Quick long_request;
    Alcotest.test_case "what is not sent" `Quick refused;
    Alcotest.test_case "bodies" `Quick bodies;
    Alcotest.test_case "header fields and the URL" `Quick the_rest_of_a_response;
    Alcotest.test_case "what cannot be read" `Quick unreadable;
    Alcotest.test_case "a connection that is cut" `Quick cut_or_closed;
    Alcotest.test_case "the size of a body" `Quick sizes;
    Alcotest.test_case "the size of a head" `Quick long_heads;
    Alcotest.test_case "a body as a stream" `Quick streams;
    Alcotest.test_case "a body in turns" `Quick turns;
    Alcotest.test_case "failures inside of the function" `Quick failures_inside;
    Alcotest.test_case "the failure of another response" `Quick failure_of_another_response;
    Alcotest.test_case "a body after the function" `Quick after_the_function;
    Alcotest.test_case "a response before the request is complete" `Quick early_response;
  ]
