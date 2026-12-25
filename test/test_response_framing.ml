(* How a response says where it ends. A client on a keep-alive connection
   takes the next bytes for the next response, so Content-Length,
   Transfer-Encoding and Connection have to match the bytes that are sent,
   whatever the handler and the middlewares put in the headers. *)

module T = Test_socket

let get ?(headers = "") ?(version = "1.1") path =
  Printf.sprintf "GET %s HTTP/%s\r\nHost: t\r\n%s\r\n" path version headers

let head path = Printf.sprintf "HEAD %s HTTP/1.1\r\nHost: t\r\n\r\n" path
let close = "Connection: close\r\n"

(* What the failing writers raise; it must never reach the client. *)
let secret = "secret-db-password"

let big_text = String.concat "\n" (List.init 4000 (fun i -> Printf.sprintf "line %d" i))

let write_chunks chunks send = List.iter send chunks

let routes =
  Kirin.router
    [ Kirin.get "/ok" (fun _ -> Kirin.text "ok");
      (* As a middleware does that changes a body after its length was set. *)
      Kirin.get "/stale" (fun _ ->
        Kirin.text "short"
        |> Kirin.with_header "Content-Length" "99999"
        |> Kirin.with_header "content-length" "3"
        |> Kirin.with_header "Transfer-Encoding" "gzip");
      Kirin.get "/big" (fun _ ->
        Kirin.text big_text
        |> Kirin.with_header "content-length" (string_of_int (String.length big_text)));
      Kirin.get "/chunks" (fun _ ->
        Kirin.Stream.response (write_chunks [ "one,"; ""; "two,"; "three" ]));
      Kirin.get "/sized" (fun _ ->
        Kirin.Stream.response ~length:8 (write_chunks [ "one,"; "two." ]));
      Kirin.get "/too-short" (fun _ -> Kirin.Stream.response ~length:8 (write_chunks [ "one," ]));
      Kirin.get "/too-long" (fun _ ->
        Kirin.Stream.response ~length:8 (write_chunks [ "one,"; "two,three" ]));
      Kirin.get "/fails" (fun _ ->
        Kirin.Stream.response (fun send -> send "partial"; failwith secret));
      Kirin.get "/flow" (fun _ ->
        Kirin.Stream.flow_response (fun sink ->
          Eio.Flow.copy (Eio.Flow.string_source big_text) sink));
      Kirin.get "/no-content" (fun _ -> Kirin.empty `No_content);
      Kirin.get "/not-modified" (fun _ ->
        Kirin.empty `Not_modified |> Kirin.with_header "etag" {|"v1"|});
      Kirin.get "/bye" (fun _ -> Kirin.text "bye" |> Kirin.with_header "Connection" "close");
      Kirin.head "/chunks" (fun _ ->
        Kirin.Stream.response (fun _ -> failwith "a HEAD request must not run the writer"));
      Kirin.head "/text" (fun _ -> Kirin.text "hello");
      Kirin.head "/known" (fun _ ->
        Kirin.empty `OK |> Kirin.with_header "Content-Length" "12345") ]

let exchange ?(handler = routes) wire = T.exchange handler wire

let check_answers what expected answers =
  Alcotest.(check (list (pair int string))) what expected
    (List.map (fun r -> (r.T.status, T.body r)) answers)

let framing r =
  match r.T.body with
  | T.No_body -> "none"
  | T.Sized _ -> "sized"
  | T.Chunked _ -> "chunked"
  | T.Until_close _ -> "until close"

let check_framing what expected r = Alcotest.(check string) what expected (framing r)

let first = function
  | r :: _ -> r
  | [] -> Alcotest.fail "no response"

(* -- headers set by handlers and middlewares ------------------------- *)

let test_stale_length_is_replaced () =
  let answers = T.responses (exchange (get "/stale" ^ get ~headers:close "/ok")) in
  check_answers "the real body, then the next response" [ (200, "short"); (200, "ok") ] answers

let gunzip s =
  let input = De.bigstring_create De.io_buffer_size in
  let output = De.bigstring_create De.io_buffer_size in
  let pos = ref 0 in
  let refill buf =
    let len = min (String.length s - !pos) De.io_buffer_size in
    Bigstringaf.blit_from_string s ~src_off:!pos buf ~dst_off:0 ~len;
    pos := !pos + len;
    len
  in
  let plain = Buffer.create (String.length s) in
  let flush buf len = Buffer.add_string plain (Bigstringaf.substring buf ~off:0 ~len) in
  match Gz.Higher.uncompress ~refill ~flush input output with
  | Ok _ -> Buffer.contents plain
  | Error (`Msg m) -> Alcotest.failf "gunzip: %s" m

let test_compressed_body_has_its_own_length () =
  let answers =
    T.responses
      (exchange ~handler:(Kirin.compress routes)
         (get ~headers:"Accept-Encoding: gzip\r\n" "/big" ^ get ~headers:close "/ok"))
  in
  let r = first answers in
  Alcotest.(check (option string)) "compressed" (Some "gzip") (T.header "content-encoding" r);
  Alcotest.(check bool) "smaller" true (String.length (T.body r) < String.length big_text);
  Alcotest.(check string) "the whole text" big_text (gunzip (T.body r));
  Alcotest.(check (list int)) "the connection goes on" [ 200; 200 ]
    (List.map (fun r -> r.T.status) answers)

let test_handler_can_close () =
  let r = T.only_response (exchange (get "/bye" ^ get "/ok")) in
  Alcotest.(check string) "the answer" "bye" (T.body r);
  Alcotest.(check (option string)) "announced" (Some "close") (T.header "connection" r)

(* -- streamed bodies -------------------------------------------------- *)

let test_stream_is_chunked () =
  let answers = T.responses (exchange (get "/chunks" ^ get ~headers:close "/ok")) in
  check_answers "every chunk, then the next response" [ (200, "one,two,three"); (200, "ok") ]
    answers;
  check_framing "framing" "chunked" (first answers)

let test_declared_length_is_sent () =
  let answers = T.responses (exchange (get "/sized" ^ get ~headers:close "/ok")) in
  check_answers "the body, then the next response" [ (200, "one,two."); (200, "ok") ] answers;
  check_framing "framing" "sized" (first answers)

(* The client must be able to tell that the body is incomplete. *)
let check_cut_short what path =
  let out = exchange (get path ^ get "/ok") in
  (match T.parse_responses out with
   | Error ([], _) -> ()
   | Error (whole, _) -> Alcotest.failf "%s: %d whole responses" what (List.length whole)
   | Ok rs ->
     Alcotest.failf "%s: looks complete: %s" what
       (String.concat ", " (List.map (fun r -> Printf.sprintf "%d %S" r.T.status (T.body r)) rs)));
  Alcotest.(check bool) (what ^ ": the exception text stays on the server") false
    (T.contains out secret)

let test_wrong_length_cuts () =
  check_cut_short "a writer that stops early" "/too-short";
  check_cut_short "a writer that goes on too long" "/too-long"

let test_failed_writer_cuts () = check_cut_short "a writer that raises" "/fails"

let test_flow_response () =
  let r = T.only_response (exchange (get ~headers:close "/flow")) in
  Alcotest.(check string) "everything the flow writer copied" big_text (T.body r)

(* Longer than what the server hands to the connection at once. *)
let long_send_bytes = 100_000

let test_concurrent_sends_stay_whole () =
  let sends = 10 in
  let send_all send letter =
    for _ = 1 to sends do send (String.make long_send_bytes letter) done
  in
  let handler =
    Kirin.router
      [ Kirin.get "/" (fun _ ->
          Kirin.Stream.response (fun send ->
            Eio.Fiber.both (fun () -> send_all send 'a') (fun () -> send_all send 'b'))) ]
  in
  let body = T.body (T.only_response (exchange ~handler (get ~headers:close "/"))) in
  Alcotest.(check int) "every byte" (2 * sends * long_send_bytes) (String.length body);
  let mixed =
    List.init (2 * sends) (fun i -> String.sub body (i * long_send_bytes) long_send_bytes)
    |> List.filter (fun part -> String.exists (fun c -> c <> part.[0]) part)
  in
  Alcotest.(check int) "sends mixed with another fiber's" 0 (List.length mixed)

let test_send_after_the_end_is_refused () =
  let escaped = ref (fun (_ : string) -> ()) in
  let handler =
    Kirin.router
      [ Kirin.get "/escape" (fun _ ->
          Kirin.Stream.response (fun send -> escaped := send; send "body"));
        Kirin.get "/late" (fun _ ->
          match !escaped "stray" with
          | () -> Kirin.text "sent"
          | exception Invalid_argument _ -> Kirin.text "refused") ]
  in
  check_answers "nothing lands in the next response" [ (200, "body"); (200, "refused") ]
    (T.responses (exchange ~handler (get "/escape" ^ get ~headers:close "/late")))

(* -- HTTP/1.0 ---------------------------------------------------------- *)

let test_http10_stream_ends_with_the_connection () =
  let r =
    T.only_response
      (exchange (get ~version:"1.0" ~headers:"Connection: keep-alive\r\n" "/chunks"))
  in
  check_framing "no chunks for an HTTP/1.0 client" "until close" r;
  Alcotest.(check string) "the body" "one,two,three" (T.body r);
  Alcotest.(check (option string)) "announced" (Some "close") (T.header "connection" r)

let test_http10_keep_alive () =
  let answers =
    T.responses
      (exchange
         (get ~version:"1.0" ~headers:"Connection: keep-alive\r\n" "/ok" ^ get ~version:"1.0" "/ok"))
  in
  check_answers "both answered" [ (200, "ok"); (200, "ok") ] answers;
  Alcotest.(check (list (option string))) "the client is told"
    [ Some "keep-alive"; Some "close" ]
    (List.map (T.header "connection") answers)

(* -- responses without a body ------------------------------------------ *)

let check_bodiless what ~meth ~status ~length wire =
  let answers = T.responses ~meths:[ meth ] (exchange (wire ^ get ~headers:close "/ok")) in
  (* A stray body would be taken for the start of the next response. *)
  check_answers what [ (status, ""); (200, "ok") ] answers;
  let r = first answers in
  Alcotest.(check (option string)) (what ^ ": length") length (T.header "content-length" r)

let test_no_content_and_not_modified () =
  check_bodiless "204" ~meth:"GET" ~status:204 ~length:None (get "/no-content");
  check_bodiless "304" ~meth:"GET" ~status:304 ~length:None (get "/not-modified")

let test_head () =
  check_bodiless "the length GET has" ~meth:"HEAD" ~status:200 ~length:(Some "5") (head "/text");
  check_bodiless "a length only the handler knows" ~meth:"HEAD" ~status:200
    ~length:(Some "12345") (head "/known");
  check_bodiless "a stream of unknown length" ~meth:"HEAD" ~status:200 ~length:None
    (head "/chunks");
  check_bodiless "not found" ~meth:"HEAD" ~status:404 ~length:(Some "9") (head "/missing")

(* -- slow and vanished clients ------------------------------------------ *)

(* More than the socket buffers between the two ends hold. *)
let flood_bytes = 256 * 1024 * 1024
let flood_chunk = String.make (64 * 1024) 'x'

(* Serves a stream that never ends by itself: it sends [produce send], and
   resolves when its switch releases what the writer holds. *)
let watched_stream produce =
  let released, release = Eio.Promise.create () in
  let handler _ =
    Kirin.Stream.response (fun send ->
      Eio.Switch.run @@ fun sw ->
      Eio.Switch.on_release sw (fun () -> Eio.Promise.resolve release ());
      produce send)
  in
  (Kirin.router [ Kirin.get "/" handler ], released)

let await_release ~clock released =
  match
    Eio.Time.with_timeout clock T.client_timeout_s (fun () -> Ok (Eio.Promise.await released))
  with
  | Ok () -> ()
  | Error `Timeout ->
    Alcotest.failf "the writer was still running after %.0fs" T.client_timeout_s

let test_stalled_client_is_dropped () =
  let sent = ref 0 in
  let handler, released =
    watched_stream (fun send ->
      while !sent < flood_bytes do
        send flood_chunk;
        sent := !sent + String.length flood_chunk
      done)
  in
  let config = { Kirin.Server.default_config with write_timeout = 0.2 } in
  T.with_connection ~config handler @@ fun ~clock flow ->
  Eio.Flow.copy_string (get "/") flow;
  (* The client reads nothing. *)
  await_release ~clock released;
  Alcotest.(check bool)
    (Printf.sprintf "the writer waited for the client (%d bytes sent)" !sent)
    true (!sent < flood_bytes)

(* A client that keeps reading, but needs many times [write_timeout] for the
   bytes the server hands over at once. *)
let test_slow_client_is_served () =
  let body = String.make (160 * 1024) 'x' in
  let handler = Kirin.router [ Kirin.get "/" (fun _ -> Kirin.text body) ] in
  let write_timeout = Kirin.Server.default_config.write_timeout in
  T.Throttled.with_client handler (get ~headers:close "/") @@ fun client ->
  let rec read () =
    match T.parse_responses (T.Throttled.received client) with
    | Ok (_ :: _ as answers) -> check_answers "the whole body" [ (200, body) ] answers
    | Ok [] | Error _ ->
      T.Throttled.take client ~bytes:1024 ~seconds:(0.9 *. write_timeout);
      read ()
  in
  read ()

(* Reads until the first chunk of the stream has arrived. *)
let read_until flow needle =
  let received = Buffer.create 256 in
  let chunk = Cstruct.create 4096 in
  while not (T.contains (Buffer.contents received) needle) do
    let n = Eio.Flow.single_read flow chunk in
    Buffer.add_string received (Cstruct.to_string ~len:n chunk)
  done

let test_client_that_leaves_stops_the_writer () =
  let handler, released =
    watched_stream (fun send ->
      send "first";
      (* Waits for an event that does not come. *)
      Eio.Fiber.await_cancel ())
  in
  T.with_connection handler @@ fun ~clock flow ->
  Eio.Flow.copy_string (get "/") flow;
  read_until flow "first";
  Alcotest.(check bool) "running while the client is there" false
    (Eio.Promise.is_resolved released);
  Eio.Flow.close flow;
  await_release ~clock released

let test_empty_send_sends_the_headers () =
  let handler, _ = watched_stream (fun send -> send ""; Eio.Fiber.await_cancel ()) in
  T.with_connection handler @@ fun ~clock flow ->
  Eio.Flow.copy_string (get "/") flow;
  match
    Eio.Time.with_timeout clock T.client_timeout_s (fun () -> Ok (read_until flow "\r\n\r\n"))
  with
  | Ok () -> ()
  | Error `Timeout -> Alcotest.fail "no headers before the first chunk"

(* A pipelined request that arrives while a stream is sent is not lost to the
   watch for the end of the connection. *)
let test_pipelined_request_during_a_stream () =
  let started, start = Eio.Promise.create () in
  let resume, continue = Eio.Promise.create () in
  let handler =
    Kirin.router
      [ Kirin.get "/ok" (fun _ -> Kirin.text "ok");
        Kirin.get "/slow" (fun _ ->
          Kirin.Stream.response (fun send ->
            send "a";
            Eio.Promise.resolve start ();
            Eio.Promise.await resume;
            send "b")) ]
  in
  T.with_connection handler @@ fun ~clock flow ->
  Eio.Flow.copy_string (get "/slow") flow;
  Eio.Promise.await started;
  Eio.Flow.copy_string (get ~headers:close "/ok") flow;
  (* Long enough for the server to have read the second request. *)
  Eio.Time.sleep clock 0.05;
  Eio.Promise.resolve continue ();
  let out = Eio.Buf_read.(parse_exn ~max_size:T.max_answer_size take_all) flow in
  check_answers "both answered" [ (200, "ab"); (200, "ok") ] (T.responses out)

(* -- files --------------------------------------------------------------- *)

let with_file content f =
  let path = Filename.temp_file "kirin_framing" ".txt" in
  Fun.protect ~finally:(fun () -> Sys.remove path) @@ fun () ->
  Out_channel.with_open_bin path (fun oc -> output_string oc content);
  f path

let file_routes path =
  Kirin.router
    [ Kirin.get "/file" (fun _ -> Kirin.stream_file ~chunk_size:1000 path);
      Kirin.get "/missing" (fun _ -> Kirin.stream_file (path ^ ".missing"));
      Kirin.get "/directory" (fun _ -> Kirin.stream_file_inline (Filename.dirname path)) ]

let check_files () =
  with_file big_text @@ fun path ->
  let answers =
    T.responses
      (exchange ~handler:(file_routes path)
         (get "/file" ^ get "/missing" ^ get ~headers:close "/directory"))
  in
  check_answers "the file, then no file" [ (200, big_text); (404, "Not Found"); (404, "Not Found") ]
    answers;
  check_framing "the length is announced" "sized" (first answers)

let test_files_blocking () = check_files ()

let test_files_eio () =
  Eio_main.run (fun env -> Kirin.Fs_compat.set_fs (Eio.Stdenv.fs env));
  check_files ()

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "Response framing"
    [ ( "headers",
        [ case "a stale length set by a handler is replaced" test_stale_length_is_replaced;
          case "a compressed body gets its own length" test_compressed_body_has_its_own_length;
          case "a handler can close the connection" test_handler_can_close ] );
      ( "stream",
        [ case "a stream is chunked" test_stream_is_chunked;
          case "a declared length is sent" test_declared_length_is_sent;
          case "a wrong length cuts the connection" test_wrong_length_cuts;
          case "a writer that raises cuts the connection" test_failed_writer_cuts;
          case "flow_response sends what the writer writes" test_flow_response;
          case "sends of two fibers do not mix" test_concurrent_sends_stay_whole;
          case "a send after the end is refused" test_send_after_the_end_is_refused ] );
      ( "HTTP/1.0",
        [ case "a stream ends with the connection" test_http10_stream_ends_with_the_connection;
          case "keep-alive is confirmed" test_http10_keep_alive ] );
      ( "no body",
        [ case "204 and 304" test_no_content_and_not_modified;
          case "HEAD" test_head ] );
      ( "client",
        [ case "a client that reads nothing is dropped" test_stalled_client_is_dropped;
          case "a client that reads slowly is served" test_slow_client_is_served;
          case "a client that leaves stops the writer" test_client_that_leaves_stops_the_writer;
          case "an empty chunk sends the headers" test_empty_send_sends_the_headers;
          case "a request sent during a stream is answered"
            test_pipelined_request_during_a_stream ] );
      ( "file",
        [ case "blocking file system" test_files_blocking;
          case "Eio file system" test_files_eio ] ) ]
