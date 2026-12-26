(* What the client sends. *)

open Scripted_server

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
    [
      `CONNECT; `Other "CONNECT"; `Other "GET / HTTP/1.1\r\nA:"; `Other "";
      (* The body of the response would be looked for where it is not. *)
      `Other "HEAD"; `Other "GET";
    ];
  check "a line break in the URL"
    (Bad_url (Bad_character { at = 19 }))
    (Client.get client "http://server.test/\r\nA: b");
  check "a password in the URL" (Bad_url User_info) (Client.get client "http://a:b@server.test/");
  check_int "nobody was asked" 0 (count server)

let tests =
  [
    Alcotest.test_case "requests" `Quick requests;
    Alcotest.test_case "a long request" `Quick long_request;
    Alcotest.test_case "what is not sent" `Quick refused;
  ]
