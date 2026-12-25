(* Requests on one keep-alive connection. The server must start reading the
   next request where the previous body ends, whether or not the handler read
   that body; a body it cannot finish reading ends the connection. *)

let max_body_size = 64

(* The server gives up on a request after this long; well past
   [Test_socket.client_timeout_s], so a server that waits on the client fails
   the test instead of answering late. *)
let server_request_timeout_s = 30.0

(* What the /boom handler fails with; it must never reach the client. *)
let secret = "secret-db-password"

(* GET /ok answers "ok", POST /echo reads its body, POST /stream-echo reads
   its body while the streamed response is written, POST /stream-ignore
   streams without reading it, POST /boom raises before reading its body;
   any other path is a 404 that never reads the body. *)
let routes =
  Kirin.router
    [ Kirin.get "/ok" (fun _ -> Kirin.text "ok");
      Kirin.post "/echo" (fun req -> Kirin.text (Kirin.body req));
      Kirin.post "/stream-echo" (fun req ->
        Kirin.Stream.response (fun yield -> yield ("got:" ^ Kirin.body req)));
      Kirin.post "/stream-ignore" (fun _ ->
        Kirin.Stream.response (fun yield -> yield "streamed"));
      Kirin.post "/boom" (fun _ -> failwith secret) ]

let post path body =
  Printf.sprintf "POST %s HTTP/1.1\r\nHost: t\r\nContent-Length: %d\r\n\r\n%s" path
    (String.length body) body

let get_then_close path =
  Printf.sprintf "GET %s HTTP/1.1\r\nHost: t\r\nConnection: close\r\n\r\n" path

(* A request whose headers announce a body of [length] bytes, followed by
   [sent], which may be shorter. *)
let post_announcing ?(extra_headers = "") path ~length sent =
  Printf.sprintf "POST %s HTTP/1.1\r\nHost: t\r\n%sContent-Length: %d\r\n\r\n%s" path
    extra_headers length sent

let expect_continue = "Expect: 100-continue\r\n"
let connection_close = "Connection: close\r\n"

let config =
  { Kirin.Server.default_config with
    max_body_size; request_timeout = server_request_timeout_s }

let exchange wire = Test_socket.exchange ~config routes wire
let only_response out = Test_socket.only_response out
let statuses out = List.map (fun r -> r.Test_socket.status) (Test_socket.responses out)
let has_close r = Test_socket.header "connection" r = Some "close"
let check_statuses what expected out = Alcotest.(check (list int)) what expected (statuses out)

let test_unread_body_is_skipped () =
  let out = exchange (post "/missing" {|{"a":1}|} ^ get_then_close "/ok") in
  check_statuses "404, then the next request on the same connection" [ 404; 200 ] out

let test_read_body_keeps_connection () =
  let out = exchange (post "/echo" "hello" ^ get_then_close "/ok") in
  check_statuses "both answered" [ 200; 200 ] out;
  match Test_socket.responses out with
  | first :: _ ->
      Alcotest.(check string) "the echo comes back" "hello" (Test_socket.body first);
      Alcotest.(check bool) "the first response keeps the connection" false (has_close first)
  | [] -> Alcotest.fail "no response"

let test_unread_body_over_limit_closes () =
  let out = exchange (post "/missing" (String.make (2 * max_body_size) 'x')) in
  check_statuses "one response, nothing read from the rest of the body" [ 404 ] out;
  Alcotest.(check bool) "connection: close" true (has_close (only_response out))

let test_too_large_closes () =
  let out = exchange (post "/echo" (String.make (2 * max_body_size) 'x')) in
  check_statuses "one 413, nothing read from the rest of the body" [ 413 ] out;
  Alcotest.(check bool) "connection: close" true (has_close (only_response out))

let test_streamed_response_reads_body () =
  let out = exchange (post "/stream-echo" "hello" ^ get_then_close "/ok") in
  check_statuses "both answered" [ 200; 200 ] out;
  match Test_socket.responses out with
  | first :: _ ->
      Alcotest.(check string) "the streamed response saw the body" "got:hello"
        (Test_socket.body first)
  | [] -> Alcotest.fail "no response"

let test_streamed_response_unread_body_is_skipped () =
  let out = exchange (post "/stream-ignore" "hello" ^ get_then_close "/ok") in
  check_statuses "the next request is read after the dropped body" [ 200; 200 ] out

let test_streamed_response_unread_body_over_limit_closes () =
  let out =
    exchange (post "/stream-ignore" (String.make (2 * max_body_size) 'x') ^ get_then_close "/ok")
  in
  check_statuses "one response, nothing read from the rest of the body" [ 200 ] out

let test_expect_continue_unsent_body_closes () =
  (* The client waits for "100 Continue" before it sends the body, and the
     server never sends one. *)
  let out =
    exchange (post_announcing ~extra_headers:expect_continue "/missing" ~length:5 "")
  in
  check_statuses "answered without waiting for the body" [ 404 ] out;
  Alcotest.(check bool) "connection: close" true (has_close (only_response out))

let test_expect_continue_read_body_keeps_connection () =
  (* The client sent the body without waiting, and the handler read it. *)
  let out =
    exchange
      (post_announcing ~extra_headers:expect_continue "/echo" ~length:5 "hello"
       ^ get_then_close "/ok")
  in
  check_statuses "both answered" [ 200; 200 ] out

let test_not_keep_alive_skips_drain () =
  (* Only part of the announced body arrives; the connection ends after this
     request anyway, so the server must not wait for the rest. *)
  let out =
    exchange (post_announcing ~extra_headers:connection_close "/missing" ~length:1000 "abc")
  in
  check_statuses "answered without waiting for the body" [ 404 ] out

let test_handler_exception_is_500_and_closes () =
  let out = exchange (post "/boom" {|{"a":1}|} ^ get_then_close "/ok") in
  check_statuses "one 500, nothing read from the unread body" [ 500 ] out;
  Alcotest.(check bool) "the exception text stays on the server" false
    (Test_socket.contains out secret);
  Alcotest.(check bool) "connection: close" true (has_close (only_response out))

let () =
  Alcotest.run "Keep-alive body"
    [ ( "body",
        [ Alcotest.test_case "an unread body is skipped" `Quick test_unread_body_is_skipped;
          Alcotest.test_case "a read body keeps the connection" `Quick
            test_read_body_keeps_connection;
          Alcotest.test_case "an unread body over the limit closes" `Quick
            test_unread_body_over_limit_closes;
          Alcotest.test_case "a body too large closes" `Quick test_too_large_closes;
          Alcotest.test_case "a streamed response can read the body" `Quick
            test_streamed_response_reads_body;
          Alcotest.test_case "an unread body is skipped after a streamed response" `Quick
            test_streamed_response_unread_body_is_skipped;
          Alcotest.test_case "an unread body over the limit closes after a streamed response"
            `Quick test_streamed_response_unread_body_over_limit_closes;
          Alcotest.test_case "Expect: 100-continue with an unsent body closes" `Quick
            test_expect_continue_unsent_body_closes;
          Alcotest.test_case "Expect: 100-continue with a read body keeps the connection"
            `Quick test_expect_continue_read_body_keeps_connection;
          Alcotest.test_case "a request that closes the connection is not drained" `Quick
            test_not_keep_alive_skips_drain;
          Alcotest.test_case "a handler exception is a 500 that closes" `Quick
            test_handler_exception_is_500_and_closes ] ) ]
