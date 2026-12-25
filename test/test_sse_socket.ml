(* [Sse.response] served over a real loopback socket. The response never ends
   by itself, so what matters is when its parts reach the client. *)

module T = Test_socket

let request = "GET /events HTTP/1.1\r\nHost: t\r\n\r\n"

(* Serves [events] and calls [f ~read_until]; [read_until needle] returns what
   has arrived once [needle] is in it. *)
let with_events events f =
  let routes = Kirin.router [ Kirin.get "/events" (fun _ -> Kirin.Sse.response events) ] in
  T.with_connection routes @@ fun ~clock flow ->
  Eio.Flow.copy_string request flow;
  let received = Buffer.create 1024 in
  let chunk = Cstruct.create 4096 in
  let rec read_until needle =
    if T.contains (Buffer.contents received) needle then Buffer.contents received
    else begin
      let n = Eio.Flow.single_read flow chunk in
      Buffer.add_string received (Cstruct.to_string ~len:n chunk);
      read_until needle
    end
  in
  f ~read_until:(fun needle ->
    match
      Eio.Time.with_timeout clock T.client_timeout_s (fun () -> Ok (read_until needle))
    with
    | Ok out -> out
    | Error `Timeout ->
      Alcotest.failf "no %S after %.0fs; received %S" needle T.client_timeout_s
        (Buffer.contents received))

let test_headers_before_the_first_event () =
  let events = Eio.Stream.create 1 in
  with_events events @@ fun ~read_until ->
  let head = read_until "\r\n\r\n" in
  Alcotest.(check bool) "200" true (T.contains head "HTTP/1.1 200 OK");
  Alcotest.(check bool) "event-stream content type" true
    (T.contains (String.lowercase_ascii head) "content-type: text/event-stream");
  Eio.Stream.add events (Kirin.Sse.data "hello");
  ignore (read_until "data: hello\n\n")

let test_events_in_order () =
  let events = Eio.Stream.create 100 in
  let count = 40 in
  let event i = Printf.sprintf "e%d;" i in
  with_events events @@ fun ~read_until ->
  for i = 1 to count do Eio.Stream.add events (Kirin.Sse.data (event i)) done;
  let out = read_until (Printf.sprintf "data: %s\n\n" (event count)) in
  let position i =
    match T.find_from out (Printf.sprintf "data: %s\n\n" (event i)) 0 with
    | Some at -> at
    | None -> Alcotest.failf "event %d is missing" i
  in
  let positions = List.init count (fun i -> position (i + 1)) in
  Alcotest.(check (list int)) "in the order they were added" (List.sort compare positions)
    positions

let () =
  Alcotest.run "SSE over a socket"
    [ ( "response",
        [ Alcotest.test_case "the headers arrive before the first event" `Quick
            test_headers_before_the_first_event;
          Alcotest.test_case "every event, in order" `Quick test_events_in_order ] ) ]
