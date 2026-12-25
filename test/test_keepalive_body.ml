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

(* -- bodies whose end is not sure ----------------------------------------- *)

(* Inside a body, so it must never be answered. *)
let inner = "GET /ok HTTP/1.1\r\nHost: t\r\n\r\n"

let chunked path body =
  Printf.sprintf "POST %s HTTP/1.1\r\nHost: t\r\nTransfer-Encoding: chunked\r\n\r\n%s" path body

(* [wire] is one request. Whatever its body holds, it gets one answer, and the
   connection is not used again. *)
let check_one_answer what expected wire =
  let out = exchange wire in
  check_statuses what [ expected ] out;
  Alcotest.(check bool) (what ^ ": connection: close") true (has_close (only_response out))

let test_get_with_a_body () =
  check_one_answer "GET" 200
    (Printf.sprintf "GET /ok HTTP/1.1\r\nHost: t\r\nContent-Length: %d\r\n\r\n%s"
       (String.length inner) inner)

let test_malformed_chunks () =
  check_one_answer "not a chunk size" 404 (chunked "/missing" ("zz\r\n" ^ inner));
  (* Valid, but cohttp reads at most 16 digits. *)
  check_one_answer "a size of 17 digits" 404
    (chunked "/missing"
       (Printf.sprintf "%017x\r\n%s\r\n0\r\n\r\n" (String.length inner) inner))

let test_two_lengths () =
  (* Whoever believes the shorter length finds a request behind the body. *)
  let short = "hello" in
  let whole = short ^ inner in
  let lengths = (String.length short, String.length whole) in
  List.iter
    (fun (first, second) ->
      check_one_answer (Printf.sprintf "Content-Length %d, then %d" first second) 404
        (Printf.sprintf
           "POST /missing HTTP/1.1\r\nHost: t\r\nContent-Length: %d\r\nContent-Length: %d\r\n\r\n%s"
           first second whole))
    [ lengths; (snd lengths, fst lengths) ];
  check_one_answer "Content-Length next to Transfer-Encoding" 404
    (Printf.sprintf
       "POST /missing HTTP/1.1\r\nHost: t\r\nContent-Length: 5\r\n\
        Transfer-Encoding: chunked\r\n\r\n0\r\n\r\n%s"
       inner)

let test_chunked_body_is_read () =
  List.iter
    (fun (path, expected) ->
      let out = exchange (chunked path "5\r\nhello\r\n0\r\n\r\n") in
      let answer = only_response out in
      Alcotest.(check string) path expected (Test_socket.body answer);
      Alcotest.(check bool) (path ^ ": connection: close") true (has_close answer))
    [ ("/echo", "hello"); ("/stream-echo", "got:hello") ]

(* The handler times out while it waits for the rest of a chunk. What arrives
   later is still that body. *)
let test_timeout_inside_a_chunk () =
  let module S = Test_socket.Scripted in
  S.with_client ~config routes (chunked "/echo" "5\r\nhello") @@ fun client ->
  S.take_everything client;
  S.wait client (1.1 *. server_request_timeout_s);
  S.send client (Printf.sprintf "\r\n%x\r\n\r\n%s\r\n0\r\n\r\n" (2 + String.length inner) inner);
  S.await_closed client;
  check_statuses "the timeout alone" [ 504 ] (S.received client)

(* RFC 9112 section 6.3: a request that announces no body has none. *)
let test_no_length_means_no_body () =
  List.iter
    (fun meth ->
      let out =
        exchange (Printf.sprintf "%s /missing HTTP/1.1\r\nHost: t\r\n\r\n" meth ^ get_then_close "/ok")
      in
      check_statuses (meth ^ " is answered at once, and so is the next request") [ 404; 200 ] out)
    [ "DELETE"; "OPTIONS"; "POST"; "PUT"; "PATCH" ];
  let out =
    exchange ("POST /echo HTTP/1.1\r\nHost: t\r\n\r\n" ^ get_then_close "/ok")
  in
  check_statuses "a handler that reads the body finds it empty" [ 200; 200 ] out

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
            test_handler_exception_is_500_and_closes;
          Alcotest.test_case "no length means no body" `Quick test_no_length_means_no_body ] );
      ( "uncertain end",
        [ Alcotest.test_case "a GET with a body" `Quick test_get_with_a_body;
          Alcotest.test_case "malformed chunks" `Quick test_malformed_chunks;
          Alcotest.test_case "two lengths" `Quick test_two_lengths;
          Alcotest.test_case "a chunked body is read" `Quick test_chunked_body_is_read;
          Alcotest.test_case "a timeout inside a chunk" `Quick test_timeout_inside_a_chunk ] ) ]
