(* Requests on one keep-alive connection. The server must start reading the
   next request where the previous body ends, whether or not the handler read
   that body; a body it cannot finish reading ends the connection. *)

let max_body_size = 64

(* The server gives up on a request after this long; well past
   [client_timeout_s], so a server that waits on the client fails the test
   instead of answering late. *)
let server_request_timeout_s = 30.0

(* How long the client waits for the server to close the connection. *)
let client_timeout_s = 5.0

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

(* Pending connections the test's listening socket queues. *)
let listen_backlog = 8

(* Writes [wire] on one connection and returns everything the server sends
   until it closes the connection. *)
let exchange wire =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let config =
    { Kirin.Server.default_config with
      max_body_size; request_timeout = server_request_timeout_s }
  in
  Eio.Switch.run @@ fun sw ->
  (* The test listens before the server and the client start, so the client
     cannot connect before the socket is listening. Kirin.Server.run listens
     inside its own fiber, and on eio_linux listening suspends that fiber. *)
  let socket =
    Eio.Net.listen net ~sw ~backlog:listen_backlog (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let addr = Eio.Net.listening_addr socket in
  Eio.Fiber.first
    (fun () ->
      Kirin.Server.serve ~config ~sw ~env ~socket routes;
      "")
    (fun () ->
      let flow = Eio.Net.connect ~sw net addr in
      Eio.Flow.copy_string wire flow;
      Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) client_timeout_s (fun () ->
        Eio.Buf_read.(parse_exn ~max_size:1_000_000 take_all) flow))

type response = { status : string; headers : (string * string) list; body : string }

let find_from s needle from =
  let n = String.length needle in
  let rec at i =
    if i + n > String.length s then None
    else if String.sub s i n = needle then Some i
    else at (i + 1)
  in
  at from

(* The chunk payloads of a chunked body that starts at [pos], and the
   position after its last chunk; [None] if the body is cut short. *)
let dechunk out pos =
  let buf = Buffer.create 64 in
  let rec chunk pos =
    match find_from out "\r\n" pos with
    | None -> None
    | Some line_end -> (
        match int_of_string_opt ("0x" ^ String.sub out pos (line_end - pos)) with
        | None -> None
        | Some 0 when line_end + 4 <= String.length out ->
            Some (Buffer.contents buf, line_end + 4)
        | Some n when n > 0 && line_end + 2 + n + 2 <= String.length out ->
            Buffer.add_string buf (String.sub out (line_end + 2) n);
            chunk (line_end + 2 + n + 2)
        | Some _ -> None)
  in
  chunk pos

(* The responses in [out], one after another, each body as long as its
   Content-Length or its chunked encoding says. Bytes that do not make a
   response end the list as one response whose status is
   "unparsed: <bytes>". *)
let responses out =
  let header line =
    match String.index_opt line ':' with
    | Some i ->
        Some
          ( String.lowercase_ascii (String.sub line 0 i),
            String.trim (String.sub line (i + 1) (String.length line - i - 1)) )
    | None -> None
  in
  let unparsed pos = { status = "unparsed: " ^ String.sub out pos (String.length out - pos); headers = []; body = "" } in
  let rec go pos acc =
    if pos >= String.length out then List.rev acc
    else
      match find_from out "\r\n\r\n" pos with
      | None -> List.rev (unparsed pos :: acc)
      | Some head_end -> (
          match String.split_on_char '\n' (String.sub out pos (head_end - pos)) |> List.map String.trim with
          | status :: lines -> (
              let headers = List.filter_map header lines in
              let body_start = head_end + 4 in
              let body =
                match List.assoc_opt "transfer-encoding" headers with
                | Some "chunked" -> dechunk out body_start
                | Some _ | None -> (
                    match Option.bind (List.assoc_opt "content-length" headers) int_of_string_opt with
                    | Some len when body_start + len <= String.length out ->
                        Some (String.sub out body_start len, body_start + len)
                    | Some _ | None -> None)
              in
              match body with
              | Some (body, next) -> go next ({ status; headers; body } :: acc)
              | None -> List.rev (unparsed pos :: acc))
          | [] -> List.rev (unparsed pos :: acc))
  in
  go 0 []

let status_lines out = List.map (fun r -> r.status) (responses out)
let has_close r = List.assoc_opt "connection" r.headers = Some "close"
let statuses = Alcotest.(list string)

let only_response out =
  match responses out with
  | [ r ] -> r
  | rs -> Alcotest.failf "expected one response, got %d" (List.length rs)

let test_unread_body_is_skipped () =
  let out = exchange (post "/missing" {|{"a":1}|} ^ get_then_close "/ok") in
  Alcotest.check statuses "404, then the next request on the same connection"
    [ "HTTP/1.1 404 Not Found"; "HTTP/1.1 200 OK" ]
    (status_lines out)

let test_read_body_keeps_connection () =
  let out = exchange (post "/echo" "hello" ^ get_then_close "/ok") in
  Alcotest.check statuses "both answered" [ "HTTP/1.1 200 OK"; "HTTP/1.1 200 OK" ]
    (status_lines out);
  match responses out with
  | first :: _ ->
      Alcotest.(check string) "the echo comes back" "hello" first.body;
      Alcotest.(check bool) "the first response keeps the connection" false (has_close first)
  | [] -> Alcotest.fail "no response"

let test_unread_body_over_limit_closes () =
  let out = exchange (post "/missing" (String.make (2 * max_body_size) 'x')) in
  Alcotest.check statuses "one response, nothing read from the rest of the body"
    [ "HTTP/1.1 404 Not Found" ] (status_lines out);
  Alcotest.(check bool) "connection: close" true (has_close (only_response out))

let test_too_large_closes () =
  let out = exchange (post "/echo" (String.make (2 * max_body_size) 'x')) in
  Alcotest.check statuses "one 413, nothing read from the rest of the body"
    [ "HTTP/1.1 413 Request Entity Too Large" ] (status_lines out);
  Alcotest.(check bool) "connection: close" true (has_close (only_response out))

let test_streamed_response_reads_body () =
  let out = exchange (post "/stream-echo" "hello" ^ get_then_close "/ok") in
  Alcotest.check statuses "both answered" [ "HTTP/1.1 200 OK"; "HTTP/1.1 200 OK" ]
    (status_lines out);
  match responses out with
  | first :: _ -> Alcotest.(check string) "the streamed response saw the body" "got:hello" first.body
  | [] -> Alcotest.fail "no response"

let test_streamed_response_unread_body_is_skipped () =
  let out = exchange (post "/stream-ignore" "hello" ^ get_then_close "/ok") in
  Alcotest.check statuses "the next request is read after the dropped body"
    [ "HTTP/1.1 200 OK"; "HTTP/1.1 200 OK" ] (status_lines out)

let test_streamed_response_unread_body_over_limit_closes () =
  let out =
    exchange (post "/stream-ignore" (String.make (2 * max_body_size) 'x') ^ get_then_close "/ok")
  in
  Alcotest.check statuses "one response, nothing read from the rest of the body"
    [ "HTTP/1.1 200 OK" ] (status_lines out)

let test_expect_continue_unsent_body_closes () =
  (* The client waits for "100 Continue" before it sends the body, and the
     server never sends one. *)
  let out =
    exchange (post_announcing ~extra_headers:expect_continue "/missing" ~length:5 "")
  in
  Alcotest.check statuses "answered without waiting for the body"
    [ "HTTP/1.1 404 Not Found" ] (status_lines out);
  Alcotest.(check bool) "connection: close" true (has_close (only_response out))

let test_expect_continue_read_body_keeps_connection () =
  (* The client sent the body without waiting, and the handler read it. *)
  let out =
    exchange
      (post_announcing ~extra_headers:expect_continue "/echo" ~length:5 "hello"
       ^ get_then_close "/ok")
  in
  Alcotest.check statuses "both answered" [ "HTTP/1.1 200 OK"; "HTTP/1.1 200 OK" ]
    (status_lines out)

let test_not_keep_alive_skips_drain () =
  (* Only part of the announced body arrives; the connection ends after this
     request anyway, so the server must not wait for the rest. *)
  let out =
    exchange (post_announcing ~extra_headers:connection_close "/missing" ~length:1000 "abc")
  in
  Alcotest.check statuses "answered without waiting for the body"
    [ "HTTP/1.1 404 Not Found" ] (status_lines out)

let contains s needle =
  let n = String.length needle in
  let rec at i = i + n <= String.length s && (String.sub s i n = needle || at (i + 1)) in
  at 0

let test_handler_exception_is_500_and_closes () =
  let out = exchange (post "/boom" {|{"a":1}|} ^ get_then_close "/ok") in
  Alcotest.check statuses "one 500, nothing read from the unread body"
    [ "HTTP/1.1 500 Internal Server Error" ] (status_lines out);
  Alcotest.(check bool) "the exception text stays on the server" false (contains out secret);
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
