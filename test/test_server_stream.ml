(* Producer-backed responses ([Stream.response], [Sse.response]) served over a
   real loopback socket. The producer fills a bounded queue that the response
   writer drains, so the two have to run at the same time: a producer that
   yields more than the queue holds, or never stops (SSE), must still reach the
   client. *)

(* How long the client waits for an answer before the test fails. *)
let client_timeout_s = 5.0

(* More chunks than the server's producer queue holds. *)
let chunk_count = 40

(* Pending connections the test's listening socket queues. *)
let listen_backlog = 8

let contains s needle =
  let n = String.length needle in
  let rec at i = i + n <= String.length s && (String.sub s i n = needle || at (i + 1)) in
  at 0

let chunk_body i = Printf.sprintf "c%d;" i

let expected_chunks = String.concat "" (List.init chunk_count (fun i -> chunk_body (i + 1)))

(* The SSE route serves events from [events]; the test puts one in before the
   request. *)
let routes events =
  Kirin.router
    [ Kirin.get "/chunks" (fun _ ->
        Kirin.Stream.response (fun yield ->
          for i = 1 to chunk_count do
            yield (chunk_body i)
          done));
      Kirin.get "/events" (fun _ -> Kirin.Sse.response events) ]

(* Sends [request] on one connection and reads until [complete] holds for
   everything received so far, or the server closes the connection. Fails
   after [client_timeout_s] seconds. *)
let exchange ~events ~complete request =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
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
      Kirin.Server.serve ~sw ~env ~socket (routes events);
      "")
    (fun () ->
      let flow = Eio.Net.connect ~sw net addr in
      Eio.Flow.copy_string request flow;
      let received = Buffer.create 1024 in
      let chunk = Cstruct.create 4096 in
      let rec read () =
        if complete (Buffer.contents received) then ()
        else
          match Eio.Flow.single_read flow chunk with
          | n ->
              Buffer.add_string received (Cstruct.to_string ~len:n chunk);
              read ()
          | exception End_of_file -> ()
      in
      match Eio.Time.with_timeout (Eio.Stdenv.clock env) client_timeout_s (fun () -> Ok (read ())) with
      | Ok () -> Buffer.contents received
      | Error `Timeout ->
          Alcotest.failf "no complete answer after %.0fs; received %S" client_timeout_s
            (Buffer.contents received))

(* The body of a chunked response: the chunk payloads in order, up to the
   zero-size chunk. *)
let dechunk out =
  let body_start =
    let rec find i =
      if i + 4 > String.length out then Alcotest.failf "no end of headers in %S" out
      else if String.sub out i 4 = "\r\n\r\n" then i + 4
      else find (i + 1)
    in
    find 0
  in
  let buf = Buffer.create 256 in
  let rec chunk pos =
    match String.index_from_opt out pos '\r' with
    | None -> Alcotest.failf "chunked body ends without the last chunk: %S" out
    | Some line_end -> (
        let size = String.sub out pos (line_end - pos) in
        match int_of_string_opt ("0x" ^ size) with
        | None -> Alcotest.failf "bad chunk size %S" size
        | Some 0 -> Buffer.contents buf
        | Some n ->
            Buffer.add_string buf (String.sub out (line_end + 2) n);
            chunk (line_end + 2 + n + 2))
  in
  chunk body_start

let test_stream_more_chunks_than_queue () =
  let events = Eio.Stream.create 1 in
  let out =
    exchange ~events
      ~complete:(fun _ -> false)
      "GET /chunks HTTP/1.1\r\nHost: t\r\nConnection: close\r\n\r\n"
  in
  Alcotest.(check bool) "200" true (contains out "HTTP/1.1 200 OK");
  Alcotest.(check string) "every chunk, in order" expected_chunks (dechunk out)

let test_sse_headers_and_first_event () =
  let events = Eio.Stream.create 1 in
  Eio.Stream.add events (Kirin.Sse.data "hello");
  let out =
    exchange ~events
      ~complete:(fun s -> contains s "data: hello\n\n")
      "GET /events HTTP/1.1\r\nHost: t\r\n\r\n"
  in
  Alcotest.(check bool) "200" true (contains out "HTTP/1.1 200 OK");
  Alcotest.(check bool) "event-stream content type" true
    (contains (String.lowercase_ascii out) "content-type: text/event-stream");
  Alcotest.(check bool) "the first event arrives" true (contains out "data: hello\n\n")

let () =
  Alcotest.run "Server producer responses"
    [ ( "producer",
        [ Alcotest.test_case "a stream longer than the queue completes" `Quick
            test_stream_more_chunks_than_queue;
          Alcotest.test_case "SSE sends headers and the first event" `Quick
            test_sse_headers_and_first_event ] ) ]
