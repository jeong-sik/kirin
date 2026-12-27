module C = Test_client
module Application = Kirin_http.Application
module Body = Kirin_http.Body
module Frame = Kirin_http.Frame
module Hpack = Kirin_http.Hpack
module Limits = Kirin_http.Limits
module Response = Kirin_http.Response

(* A client with HTTP/2 that does what a test says. *)
type t = {
  c : C.t;
  encoder : Hpack.Encoder.t;
  decoder : Hpack.Decoder.t;
}

let client c = { c; encoder = Hpack.Encoder.create (); decoder = Hpack.Decoder.create () }

(* What it sends *)

let preface = "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n"
let send t write = C.send t.c (Test_frame.written write)

let encoded t list =
  let block = Buffer.create 100 in
  Hpack.Encoder.encode t.encoder block list;
  Buffer.contents block

let fields t ?(ends = true) stream list =
  send t (fun out -> Frame.fields out ~stream ~ends_stream:ends (encoded t list))

let a_request ?(meth = "GET") path =
  [ ":method", meth; ":scheme", "http"; ":path", path; ":authority", "t" ]

let request t ?ends ?meth ?(more = []) stream path =
  fields t ?ends stream (a_request ?meth path @ more)

let data_frame ~ends stream s =
  let length = String.length s in
  let frame = Cstruct.create (Frame.header_size + length) in
  Frame.set_data_header frame ~stream ~ends_stream:ends length;
  Cstruct.blit_from_string s 0 frame Frame.header_size length;
  Cstruct.to_string frame

let data t ?(ends = false) stream s = C.send t.c (data_frame ~ends stream s)
let reset t stream = send t (fun out -> Frame.reset out ~stream Cancel)
let window t stream n = send t (fun out -> Frame.window out ~stream n)

(* What it gets *)

let decode t block =
  match Hpack.Decoder.decode t.decoder ~limit:max_int (Cstruct.to_string block) with
  | Ok fields -> fields
  | Error _ -> Alcotest.fail "the server sends fields that nobody can read"

(* The length and the date are in every response: one test looks at them. *)
let show_fields t block =
  let fields = decode t block in
  let is_shown (name, _) = not (List.mem name [ ":status"; "content-length"; "date" ]) in
  List.assoc ":status" fields
  ^ String.concat ""
      (List.map (fun (name, value) -> Fmt.str ", %s: %s" name value) (List.filter is_shown fields))

let longest_shown = 200

let show t (stream, frame) =
  match frame with
  | Ok (Frame.Fields { block; ends_stream; ends_block = true }) ->
    Fmt.str "%d: %s%s" stream (show_fields t block) (if ends_stream then ", the end" else "")
  | Ok (Data_of { data; ends_stream }) when Cstruct.length data > longest_shown ->
    Fmt.str "%d: %d bytes%s" stream (Cstruct.length data) (if ends_stream then ", the end" else "")
  | Ok _ | Error _ -> Fmt.str "%d: %s" stream (Test_frame.result frame)

(* The frames since the last time. *)
let news t =
  Test_outbox.settle ();
  List.map (show t) (Test_outbox.news t.c)

let check name t expected = Alcotest.(check (list string)) name expected (news t)

(* What a server says before it has heard anything. *)
let greeting { Limits.streams; head_size; _ } =
  [
    Fmt.str "0: settings: streams %d, fields %d" streams head_size;
    Fmt.str "0: window %d" (Frame.max_number - Frame.default_window);
  ]

let acknowledged = "0: settings acknowledged"
let beginning limits = greeting limits @ [ acknowledged ]

let sorry _ failure = C.text ~status:(Application.failure_status failure) "sorry"

(* A client that has begun. *)
let begun ?(limits = Limits.default) ?(settings = []) c =
  let t = client c in
  C.send c preface;
  send t (fun out -> Frame.settings out settings);
  check "the beginning" t (beginning limits);
  t

let agreed = C.agreed (Some "h2")

let with_client ?limits ?load ?settings ?before respond fn =
  C.with_client ?limits ?load ~on_failure:sorry ?before ~secure:agreed respond (fun c ->
    fn (begun ?limits ?settings c))

(* How the requests have ended, when the server is done with the connection. *)
let check_endings t expected =
  C.leave t.c;
  ignore (C.await_closed t.c : float);
  Alcotest.(check (list string)) "how it ended" expected (C.endings t.c)

(* The server is done with the connection [seconds] after the beginning. *)
let check_closed name seconds t =
  Test_connection.check_time name seconds (C.await_closed t.c)

let answered stream text = [ Fmt.str "%d: 200" stream; Fmt.str "%d: data %S, the end" stream text ]
let ok ~sleep:_ _ = C.text "ok"
let patient = { Limits.default with handler = infinity }

(* The window of a body does not grow when somebody begins to read it, so no frame says
   that. *)
let fixed_window = { patient with window = Frame.default_window }

(* ["/3"] waits for three seconds. *)
let waits ~sleep (r : Application.request) =
  sleep (float_of_string (String.sub r.target.path 1 (String.length r.target.path - 1)));
  C.text r.target.path

(* -- requests and responses ------------------------------------------- *)

let beginnings () =
  let begins fn = C.with_client ~secure:agreed ok (fun c -> fn (client c)) in
  let whole = preface ^ Test_frame.written (fun out -> Frame.settings out []) in
  let first = greeting Limits.default in
  begins (fun t ->
    check "the server does not wait" t first;
    String.iter (fun c -> C.send t.c (String.make 1 c)) whole;
    check "byte by byte" t [ acknowledged ];
    request t 1 "/";
    check "a request" t (answered 1 "ok"));
  let refused name wire =
    begins (fun t ->
      C.send t.c wire;
      check name t (first @ [ "0: going away after 0: PROTOCOL_ERROR" ]);
      Alcotest.(check bool) "this side has ended" true (Option.is_some t.c.shut_down_at))
  in
  refused "HTTP/1.1" "GET / HTTP/1.1\r\nHost: t\r\n\r\n";
  refused "another frame first"
    (preface ^ Test_frame.written (fun out -> Frame.ping_answered out "12345678"));
  begins (fun t ->
    C.send t.c "PRI";
    t.c.sleep (Limits.default.head -. 1.);
    check "there is still time" t first;
    t.c.sleep 2.;
    check "too slow" t [ "0: going away after 0: NO_ERROR" ])

let echo ~sleep:_ (r : Application.request) = C.text (Body.to_string r.body)
let post t ?(more = []) stream = request t ~meth:"POST" ~ends:false ~more stream "/"

let in_pieces () =
  let block =
    let encoder = Hpack.Encoder.create () in
    fun list ->
      let out = Buffer.create 100 in
      Hpack.Encoder.encode encoder out list;
      Buffer.contents out
  in
  let head = block (a_request ~meth:"POST" "/") in
  let trailers = block [ "x-a", "b" ] in
  let wire =
    String.concat ""
      [
        preface;
        Test_frame.written (fun out ->
          Frame.settings out [];
          Frame.fields out ~stream:1 ~ends_stream:false head);
        data_frame ~ends:false 1 "hello";
        Test_frame.written (fun out -> Frame.fields out ~stream:1 ~ends_stream:true trailers);
      ]
  in
  for cut = 0 to String.length wire - 1 do
    C.with_client ~limits:fixed_window ~secure:agreed echo (fun c ->
      List.iter (C.send c) (Wire.split [ cut ] wire);
      check (Fmt.str "cut at %d" cut) (client c) (beginning fixed_window @ answered 1 "hello"))
  done

let responses () =
  let respond ~sleep:_ (r : Application.request) =
    match r.target.path with
    | "/text" -> C.text ~headers:[ "X-A", "b"; "Connection", "x"; "Content-Length", "7" ] "hello"
    | "/empty" -> C.text ""
    | "/none" -> C.text ~status:`No_content ""
    | "/stream" -> C.stream (fun send -> send "a"; send ""; send "bc")
    | "/sized" -> C.stream ~length:3 (fun send -> send "abc")
    | _ -> C.stream (fun _ -> ())
  in
  with_client respond @@ fun t ->
  let written () = List.fold_left (fun sum (_, s) -> sum + String.length s) 0 t.c.writes in
  let writes_before = List.length t.c.writes and written_before = written () in
  request t 1 "/text";
  Test_outbox.settle ();
  Alcotest.(check int) "in one write" 1 (List.length t.c.writes - writes_before);
  (match Test_outbox.news t.c with
   | (1, Ok (Fields { block; ends_stream = false; ends_block = true })) :: _ ->
     Alcotest.(check (list (pair string string)))
       "all fields"
       [
         ":status", "200"; "x-a", "b"; "content-length", "5";
         "date", "Thu, 01 Jan 1970 00:00:00 GMT";
       ]
       (decode t block)
   | _ -> Alcotest.fail "no response");
  request t 3 "/text" ~meth:"HEAD";
  check "for HEAD" t [ "3: 200, x-a: b, the end" ];
  request t 5 "/empty";
  check "an empty one" t [ "5: 200, the end" ];
  request t 7 "/none";
  check "without a body" t [ "7: 204, the end" ];
  request t 9 "/stream";
  check "a stream" t
    [ "9: 200"; {|9: data "a"|}; {|9: data "bc"|}; {|9: data "", the end|} ];
  request t 11 "/sized";
  check "of a known length" t [ "11: 200"; {|11: data "abc"|}; {|11: data "", the end|} ];
  request t 13 "/silent";
  check "without bytes" t [ "13: 200"; {|13: data "", the end|} ];
  check_endings t
    [
      "GET /text 200 whole"; "HEAD /text 200 whole"; "GET /empty 200 whole"; "GET /none 204 whole";
      "GET /stream 200 whole"; "GET /sized 200 whole"; "GET /silent 200 whole";
    ];
  Alcotest.(check int) "every byte belongs to one of them" (written () - written_before)
    (List.fold_left ( + ) 0 (Test_connection.sent t.c))

(* What a handler finds out about a request. *)
let seen ~sleep:_ (r : Application.request) =
  let { Kirin_http.Head.meth; headers; authority; version; _ } = r.head in
  C.text
    (Fmt.str "%s %s?%s %s %b [%s] %s" (Http.Method.to_string meth) r.target.path
       (Option.value r.target.query ~default:"-")
       (Option.value authority ~default:"-")
       (version = `HTTP_2)
       (String.concat "; "
          (List.map (fun (name, value) -> name ^ ": " ^ value) (Http.Header.to_list headers)))
       (Option.fold (Body.length r.body) ~none:"?" ~some:string_of_int))

let what_a_handler_sees () =
  with_client seen @@ fun t ->
  request t 1 "/a?b=1" ~more:[ "accept", "*/*"; "cookie", "a=1"; "cookie", "b=2" ];
  check "a GET" t (answered 1 "GET /a?b=1 t true [cookie: a=1; b=2; host: t; accept: */*] 0");
  request t 3 "/" ~meth:"PUT" ~ends:false ~more:[ "content-length", "2" ];
  data t 3 ~ends:true "ab";
  check "a body with a length" t
    (answered 3 "PUT /?- t true [host: t; content-length: 2] 2");
  request t 5 "/" ~meth:"PUT" ~ends:false;
  data t 5 ~ends:true "ab";
  check "one without" t (answered 5 "PUT /?- t true [host: t] ?");
  request t 7 "*" ~meth:"OPTIONS";
  check "for the whole server" t [ "7: 200, the end" ]

let bodies () =
  let limits = { fixed_window with body_size = 10; body = 5. } in
  with_client ~limits echo @@ fun t ->
  post t 1;
  data t 1 "ab";
  data t 1 "cd";
  check "not the whole body" t [];
  data t 1 ~ends:true "";
  check "in pieces" t (answered 1 "abcd");
  post t 3 ~more:[ "content-length", "4" ];
  data t 3 "abcd";
  check "a length is enough" t (answered 3 "abcd" @ [ "3: reset NO_ERROR" ]);
  data t 3 ~ends:true "";
  post t 5;
  data t 5 "ab";
  fields t 5 [ "x-checksum", "1" ];
  check "with trailers" t (answered 5 "ab");
  post t 7 ~more:[ "expect", "100-continue" ];
  check "the client may go on" t [ "7: 100" ];
  data t 7 ~ends:true "ab";
  check "and does" t (answered 7 "ab");
  post t 9;
  data t 9 "12345678901";
  check "too long" t [ "9: 413"; {|9: data "sorry", the end|}; "9: reset NO_ERROR" ];
  post t 11;
  data t 11 "ab";
  t.c.sleep 4.5;
  check "there is still time" t [];
  t.c.sleep 1.;
  check "too slow" t [ "11: 408"; {|11: data "sorry", the end|}; "11: reset NO_ERROR" ];
  check_endings t
    [
      "POST / 200 whole"; "POST / 200 whole"; "POST / 200 whole"; "POST / 200 whole";
      "POST / 413 whole"; "POST / 408 whole";
    ]

(* The padding of a frame and the byte with its length use the window too (§6.1). *)
let padding () =
  let respond ~sleep (r : Application.request) =
    if r.target.path = "/wait" then Eio.Fiber.await_cancel ();
    echo ~sleep r
  in
  with_client ~limits:fixed_window respond @@ fun t ->
  let padded stream ~ends s n =
    let zeros = String.concat "" (List.init n (fun _ -> "00")) in
    C.send t.c
      (Test_frame.frame
         (Fmt.str "00%02x%08x" (if ends then 0x09 else 0x08) stream)
         (Fmt.str "%02x%s%s" n (Test_hpack.to_hex s) zeros))
  in
  post t 1;
  padded 1 ~ends:false "a" 3;
  padded 1 ~ends:true "b" 0;
  check "it is no part of the body" t (answered 1 "ab");
  request t 3 "/wait" ~meth:"POST" ~ends:false;
  for _ = 1 to 127 do padded 3 ~ends:false "a" 255 done;
  check "less than a half of the window" t [];
  padded 3 ~ends:false "a" 255;
  check "a half goes back to the client" t [ "3: window 32768" ]

(* Nobody reads them, but both sides have to remember the same fields afterwards. *)
let long_trailers () =
  let respond ~sleep (r : Application.request) =
    if r.head.meth = `POST then echo ~sleep r else seen ~sleep r
  in
  with_client ~limits:{ fixed_window with head_size = 1000 } respond @@ fun t ->
  post t 1;
  data t 1 "ab";
  fields t 1 [ "x-a", String.make 1000 'a'; "x-b", "c" ];
  check "the body is whole" t (answered 1 "ab");
  request t 3 "/" ~more:[ "x-b", "c" ];
  check "the next request" t (answered 3 "GET /?- t true [host: t; x-b: c] 0")

(* The window of the connection is two gigabytes. A client gets back what it has used of
   it, also for a body that nobody wants. *)
let a_gigabyte () =
  with_client ok @@ fun t ->
  post t 1;
  check "a response before the end of the request" t (answered 1 "ok" @ [ "1: reset NO_ERROR" ]);
  let half = (Frame.max_number / 2) + 1 in
  let frame = data_frame ~ends:false 1 (String.make Frame.max_size 'x') in
  for _ = 2 to half / Frame.max_size do C.send t.c frame done;
  check "less than a half" t [];
  C.send t.c frame;
  check "a half" t [ Fmt.str "0: window %d" half ]

(* A fiber that outlives its request. *)
let body_after_the_end () =
  let outcome = ref "nothing" in
  let respond ~sw ~sleep (r : Application.request) =
    Eio.Fiber.fork ~sw (fun () ->
      sleep 1.;
      outcome :=
        match Body.to_string r.body with
        | body -> body
        | exception Body.Failed Cut_short -> "cut short");
    C.text "ok"
  in
  C.with_client_and_switch ~secure:agreed respond (fun c ->
    let t = begun c in
    post t 1;
    check "the response" t (answered 1 "ok" @ [ "1: reset NO_ERROR" ]);
    t.c.sleep 2.;
    check "nothing for a stream that has ended" t [];
    Alcotest.(check string) "the body" "cut short" !outcome)

let send_after_the_end () =
  let outcome = ref "nothing" in
  let respond ~sw ~sleep _ =
    C.stream (fun send ->
      Eio.Fiber.fork ~sw (fun () ->
        sleep 1.;
        outcome :=
          match send "late" with () -> "sent" | exception Invalid_argument _ -> "refused");
      send "in time")
  in
  C.with_client_and_switch ~secure:agreed respond (fun c ->
    let t = begun c in
    request t 1 "/";
    check "the response" t [ "1: 200"; {|1: data "in time"|}; {|1: data "", the end|} ];
    t.c.sleep 2.;
    check "nothing for a stream that has ended" t [];
    Alcotest.(check string) "send" "refused" !outcome)

(* Work that goes on when the handler has returned. *)
let forks () =
  let ended = ref [] in
  let respond ~sleep (r : Application.request) =
    let path = r.target.path in
    let result =
      r.fork (fun () ->
        Fun.protect
          (fun () -> sleep 5.; "later")
          ~finally:(fun () -> ended := path :: !ended))
    in
    if path = "/forgotten" then C.text "ok"
    else C.stream (fun send -> send "now"; send (Eio.Promise.await_exn result))
  in
  with_client ~limits:patient respond @@ fun t ->
  request t 1 "/awaited";
  request t 3 "/given-up";
  request t 5 "/forgotten";
  check "what does not need it" t
    [
      "1: 200"; "3: 200"; "5: 200"; {|1: data "now"|}; {|3: data "now"|};
      {|5: data "ok", the end|};
    ];
  Alcotest.(check (list string)) "it ends with its response" [ "/forgotten" ] !ended;
  reset t 3;
  check "nothing more for somebody who has left" t [];
  Alcotest.(check (list string)) "it ends with its client" [ "/given-up"; "/forgotten" ] !ended;
  t.c.sleep 6.;
  check "a body that waits for it" t [ {|1: data "later"|}; {|1: data "", the end|} ]

let slow_handler () =
  with_client ~limits:{ Limits.default with handler = 5. } waits @@ fun t ->
  request t 1 "/10";
  request t 3 "/4";
  t.c.sleep 4.5;
  check "in time" t (answered 3 "/4");
  t.c.sleep 1.;
  check "too late" t [ "1: 504"; {|1: data "sorry", the end|} ]

(* A client gets a 504 for a writer that is too slow before its first bytes. But a stream whose
   window is closed sends its head, and then waits for as long as the client wants. *)
let slow_writer () =
  let respond ~sleep (r : Application.request) =
    let write { Response.send; await_turn; _ } =
      await_turn ();
      match r.time.inside (fun _ -> sleep 10.) with
      | Ok () -> send "abc"
      | Error `Timeout -> raise Application.Too_slow
    in
    { Response.status = `OK; headers = Http.Header.init (); body = Stream { length = None; write } }
  in
  let limits = { Limits.default with handler = 5. } in
  with_client ~limits respond (fun t ->
    request t 1 "/";
    t.c.sleep 4.5;
    check "there is still time" t [];
    t.c.sleep 1.;
    check "too late" t [ "1: 504"; {|1: data "sorry", the end|} ]);
  with_client ~limits ~settings:[ Initial_window_size 0 ] respond (fun t ->
    request t 1 "/";
    check "the head" t [ "1: 200" ];
    t.c.sleep 20.;
    window t 1 100;
    t.c.sleep 11.;
    check "a turn that comes late" t [ {|1: data "abc"|}; {|1: data "", the end|} ])

(* A body that is larger than all windows. The client sends what it may. Another one that
   nobody reads is not in the way. *)
let large_body () =
  let limits = { patient with window = 100_000 } in
  let respond ~sleep:_ (r : Application.request) =
    if r.target.path = "/wait" then Eio.Fiber.await_cancel ();
    C.text (string_of_int (String.length (Body.to_string r.body)))
  in
  with_client ~limits respond @@ fun t ->
  request t 1 "/wait" ~meth:"POST" ~ends:false;
  for _ = 1 to 3 do data t 1 (String.make Frame.max_size 'x') done;
  data t 1 (String.make (Frame.max_size - 1) 'x');
  let rec upload ~allowed ~left =
    let more =
      List.fold_left
        (fun sum (_, frame) ->
          match frame with
          | Ok (Frame.Window n) -> sum + n
          | Ok _ | Error _ -> Alcotest.fail "something else than a window")
        0
        (Test_outbox.settle ();
         Test_outbox.news t.c)
    in
    let allowed = allowed + more in
    if allowed = 0 then Alcotest.failf "the window stays closed, with %d bytes left" left;
    let n = min (min allowed left) Frame.max_size in
    data t 3 ~ends:(n = left) (String.make n 'x');
    if n < left then upload ~allowed:(allowed - n) ~left:(left - n)
  in
  post t 3;
  upload ~allowed:Frame.default_window ~left:1_000_000;
  let is_window = String.starts_with ~prefix:"3: window" in
  Alcotest.(check (list string)) "all of it" (answered 3 "1000000")
    (List.filter (fun frame -> not (is_window frame)) (news t))

let at_the_same_time () =
  with_client waits @@ fun t ->
  request t 1 "/3";
  request t 3 "/1";
  request t 5 "/2";
  t.c.sleep 1.5;
  check "the second is the first" t (answered 3 "/1");
  t.c.sleep 1.;
  check "then the third" t (answered 5 "/2");
  t.c.sleep 1.;
  check "and the first" t (answered 1 "/3")

(* A stream that waits for its window does not stop the others. *)
let windows () =
  let limits = { Limits.default with write = 10. } in
  let respond ~sleep:_ (r : Application.request) =
    C.text (if r.target.path = "/long" then "abcdef" else "ok")
  in
  with_client ~limits ~settings:[ Initial_window_size 3 ] respond @@ fun t ->
  request t 1 "/long";
  request t 3 "/";
  request t 5 "/long";
  check "as much as it may" t
    [
      "1: 200"; "3: 200"; "5: 200"; {|1: data "abc"|}; {|3: data "ok", the end|};
      {|5: data "abc"|};
    ];
  window t 1 100;
  check "the rest" t [ {|1: data "def", the end|} ];
  t.c.sleep 9.;
  check "there is still time" t [];
  t.c.sleep 2.;
  check "a client that does not want it" t [ "5: reset CANCEL" ];
  check_endings t [ "GET / 200 whole"; "GET /long 200 whole"; "GET /long 200 stalled" ]

(* -- the end of a stream ---------------------------------------------- *)

let resets () =
  let ended = ref [] in
  let respond ~sleep (r : Application.request) =
    Fun.protect
      (fun () -> waits ~sleep r)
      ~finally:(fun () -> ended := r.target.path :: !ended)
  in
  with_client ~limits:patient respond @@ fun t ->
  request t 1 "/100";
  request t 3 "/50";
  reset t 1;
  check "nothing is sent for it" t [];
  Alcotest.(check (list string)) "its handler has ended" [ "/100" ] !ended;
  request t 5 "/0";
  check "the connection goes on" t (answered 5 "/0");
  t.c.sleep 51.;
  check "and so do the others" t (answered 3 "/50");
  reset t 3;
  window t 1 1;
  check "too late to mean something" t [];
  check_endings t [ "GET /100 - the client left"; "GET /0 200 whole"; "GET /50 200 whole" ]

(* What a server does around a request may wait before the work begins. *)
let gone_before_its_turn () =
  let turn, begin_work = Eio.Promise.create () in
  let served = ref 0 in
  let respond ~sleep:_ _ = incr served; C.text "ok" in
  with_client ~before:(fun () -> Eio.Promise.await turn) respond @@ fun t ->
  request t 1 "/";
  request t 3 "/";
  reset t 1;
  check "it is nobody's turn" t [];
  Eio.Promise.resolve begin_work ();
  check "the one who is still there" t (answered 3 "ok");
  Alcotest.(check int) "nobody works for the other one" 1 !served;
  check_endings t [ "GET / - the client left"; "GET / 200 whole" ]

let failures () =
  let respond ~sleep:_ (r : Application.request) =
    match r.target.path with
    | "/handler" -> failwith "a defect"
    | "/writer" -> C.stream (fun _ -> failwith "a defect")
    | "/late" -> C.stream (fun send -> send "a"; failwith "a defect")
    | "/short" -> C.stream ~length:3 (fun send -> send "a")
    | "/header" -> C.text ~headers:[ "x-a", "a\r\nb" ] "ok"
    | _ ->
      {
        Response.status = `Switching_protocols;
        headers = Http.Header.init ();
        body = Upgrade ignore;
      }
  in
  with_client respond @@ fun t ->
  let is_answered stream path =
    request t stream path;
    check path t [ Fmt.str "%d: 500" stream; Fmt.str {|%d: data "sorry", the end|} stream ]
  in
  is_answered 1 "/handler";
  is_answered 3 "/writer";
  is_answered 5 "/header";
  is_answered 7 "/upgrade";
  let is_cut stream path =
    request t stream path;
    check path t
      [
        Fmt.str "%d: 200" stream; Fmt.str {|%d: data "a"|} stream;
        Fmt.str "%d: reset INTERNAL_ERROR" stream;
      ]
  in
  is_cut 9 "/late";
  is_cut 11 "/short";
  check_endings t
    [
      "GET /handler 500 whole"; "GET /writer 500 whole"; "GET /header 500 whole";
      "GET /upgrade 500 whole"; "GET /late 200 cut"; "GET /short 200 cut";
    ];
  Alcotest.(check int) "troubles" 2 (List.length t.c.troubles)

let malformed () =
  with_client ~limits:{ Limits.default with head_size = 1000 } ok @@ fun t ->
  let next = ref (-1) in
  let refuses name ~status ~ends list =
    next := !next + 2;
    fields t !next list;
    check name t
      ([ Fmt.str "%d: %d" !next status ]
       @
       if ends then [ Fmt.str {|%d: data "sorry", the end|} !next ]
       else
         [ Fmt.str {|%d: data "sorry"|} !next; Fmt.str "%d: reset PROTOCOL_ERROR" !next ])
  in
  let breaks_the_rules name list = refuses name ~status:400 ~ends:false list in
  breaks_the_rules "a field about the connection" (a_request "/" @ [ "connection", "close" ]);
  breaks_the_rules "capital letters" (a_request "/" @ [ "X-A", "b" ]);
  breaks_the_rules "no path" [ ":method", "GET"; ":scheme", "http"; ":authority", "t" ];
  breaks_the_rules "a length that is none" (a_request "/" @ [ "content-length", "x" ]);
  breaks_the_rules "a length without a body" (a_request "/" @ [ "content-length", "5" ]);
  let refuses = refuses ~ends:true in
  refuses "a path without a slash" ~status:400 (a_request "a");
  refuses "a tunnel" ~status:501 [ ":method", "CONNECT"; ":authority", "t:1" ];
  refuses "too many fields" ~status:431 (a_request "/" @ [ "x-a", String.make 1000 'a' ]);
  next := !next + 2;
  request t !next "/";
  check "the connection goes on" t (answered !next "ok");
  check_endings t
    [
      "? 400 whole"; "? 400 whole"; "? 400 whole"; "GET / 400 whole"; "GET / 400 whole";
      "? 400 whole"; "? 501 whole"; "? 431 whole"; "GET / 200 whole";
    ]

(* The client breaks the rules on one stream. The others do not notice. *)
let errors_of_a_stream () =
  let ended = ref 0 in
  let respond ~sleep (r : Application.request) =
    Fun.protect ~finally:(fun () -> incr ended) (fun () ->
      if r.target.path = "/wait" then Eio.Fiber.await_cancel ();
      echo ~sleep r)
  in
  with_client ~limits:fixed_window respond @@ fun t ->
  let next = ref (-1) in
  let breaks name code begin_with go_on =
    next := !next + 2;
    let before = !ended in
    begin_with !next;
    check name t [];
    go_on !next;
    check name t [ Fmt.str "%d: reset %s" !next code ];
    Alcotest.(check int) (name ^ ": the handler has ended") (before + 1) !ended
  in
  let of_three id = post t id ~more:[ "content-length", "3" ] in
  let without_length id = post t id in
  breaks "more data than announced" "PROTOCOL_ERROR" of_three (fun id -> data t id "abcd");
  breaks "less" "PROTOCOL_ERROR" of_three (fun id -> data t id ~ends:true "ab");
  breaks "HEADERS in the middle" "PROTOCOL_ERROR" without_length (fun id ->
    fields t id ~ends:false [ "x-a", "b" ]);
  breaks "trailers with a path" "PROTOCOL_ERROR" without_length (fun id ->
    fields t id [ ":path", "/" ]);
  let wait id = request t id "/wait" in
  breaks "DATA after the end" "STREAM_CLOSED" wait (fun id -> data t id "a");
  breaks "HEADERS after the end" "STREAM_CLOSED" wait (fun id -> fields t id [ "x-a", "b" ]);
  breaks "a window of nothing" "PROTOCOL_ERROR" wait (fun id -> window t id 0);
  breaks "too large a window" "FLOW_CONTROL_ERROR" wait (fun id ->
    window t id Frame.max_number);
  breaks "more than the window" "FLOW_CONTROL_ERROR"
    (fun id -> request t id ~meth:"POST" ~ends:false "/wait")
    (fun id ->
      for _ = 1 to 4 do data t id (String.make Frame.max_size 'x') done);
  next := !next + 2;
  request t !next "/";
  check "the connection goes on" t [ Fmt.str "%d: 200, the end" !next ];
  data t !next "a";
  check "DATA for one that has ended" t [ Fmt.str "%d: reset STREAM_CLOSED" !next ];
  data t !next "a";
  check "is answered once" t []

(* The end of a request does not matter any more when the response is complete. *)
let answers_before_the_end () =
  with_client seen @@ fun t ->
  post t 1;
  check "a request that nobody reads" t
    (answered 1 "POST /?- t true [host: t] ?" @ [ "1: reset NO_ERROR" ]);
  data t 1 "abc";
  window t 1 10;
  window t 1 0;
  fields t 1 [ "x-new", "value" ];
  reset t 1;
  check "what the client has sent before it knew" t [];
  request t 3 "/" ~more:[ "x-new", "value" ];
  check "both sides remember the same fields" t
    (answered 3 "GET /?- t true [host: t; x-new: value] 0")

(* -- the connection --------------------------------------------------- *)

let errors_of_the_connection () =
  let check name code write =
    with_client ~limits:patient waits @@ fun t ->
    request t 1 "/100";
    request t 3 "/0";
    check "before" t (answered 3 "/0");
    write t;
    check name t [ Fmt.str "0: going away after 3: %s" code ];
    Alcotest.(check bool) (name ^ ": this side has ended") true
      (Option.is_some t.c.shut_down_at);
    check_endings t [ "GET /0 200 whole"; "GET /100 - the client left" ]
  in
  let frame name code head payload =
    check name code (fun t -> C.send t.c (Test_frame.frame head payload))
  in
  check "an even stream" "PROTOCOL_ERROR" (fun t -> request t 4 "/");
  check "the stream of the connection" "PROTOCOL_ERROR" (fun t -> request t 0 "/");
  check "a stream that has ended" "STREAM_CLOSED" (fun t -> request t 3 "/");
  check "DATA for none" "PROTOCOL_ERROR" (fun t -> data t 5 "a");
  check "RST_STREAM for none" "PROTOCOL_ERROR" (fun t -> reset t 5);
  check "WINDOW_UPDATE for none" "PROTOCOL_ERROR" (fun t -> window t 5 1);
  check "for one that only a server opens" "PROTOCOL_ERROR" (fun t -> window t 2 1);
  check "a window of nothing for none" "PROTOCOL_ERROR" (fun t -> window t 5 0);
  check "too large a window" "FLOW_CONTROL_ERROR" (fun t -> window t 0 Frame.max_number);
  frame "a pushed response" "PROTOCOL_ERROR" "050400000001" "0000000282";
  frame "CONTINUATION alone" "PROTOCOL_ERROR" "090400000001" "82";
  frame "half a setting" "FRAME_SIZE_ERROR" "040000000000" "00";
  frame "fields that nobody can read" "COMPRESSION_ERROR" "010500000005" "80";
  frame "the same for a stream that is open" "COMPRESSION_ERROR" "010500000001" "80";
  check "a frame that is too long" "FRAME_SIZE_ERROR" (fun t ->
    C.send t.c (Test_hpack.of_hex "004001000000000001"));
  check "another frame between the fields" "PROTOCOL_ERROR" (fun t ->
    C.send t.c (Test_frame.frame "010100000005" "82");
    send t (fun out -> Frame.ping_answered out "12345678"));
  check "fields that go on for another stream" "PROTOCOL_ERROR" (fun t ->
    C.send t.c (Test_frame.frame "010100000005" "82");
    C.send t.c (Test_frame.frame "090400000007" "84"));
  check "a wrong frame between the fields" "PROTOCOL_ERROR" (fun t ->
    C.send t.c (Test_frame.frame "010100000005" "82");
    C.send t.c (Test_frame.frame "020000000005" "00"));
  check "fields without an end" "ENHANCE_YOUR_CALM" (fun t ->
    C.send t.c (Test_frame.frame "010100000005" "82");
    let part = String.concat "" (List.init 10_000 (fun _ -> "82")) in
    for _ = 1 to 7 do C.send t.c (Test_frame.frame "090000000005" part) done)

let fields_in_pieces () =
  with_client seen @@ fun t ->
  let value = String.make 40_000 '~' in
  let block = encoded t (a_request "/" @ [ "x-a", value ]) in
  Alcotest.(check bool) "it does not fit into two frames" true
    (String.length block > 2 * Frame.max_size);
  send t (fun out -> Frame.fields out ~stream:1 ~ends_stream:true block);
  Test_outbox.settle ();
  let size =
    List.fold_left
      (fun size (_, frame) ->
        match frame with
        | Ok (Frame.Data_of { data; _ }) -> size + Cstruct.length data
        | Ok _ | Error _ -> size)
      0 (Test_outbox.news t.c)
  in
  Alcotest.(check int) "the handler sees them"
    (String.length "GET /?- t true [host: t; x-a: ] 0" + String.length value)
    size

let too_many_streams () =
  let limits = { patient with streams = 2 } in
  with_client ~limits waits @@ fun t ->
  List.iter (fun id -> request t id "/10") [ 1; 3; 5 ];
  check "one more than allowed" t [ "5: reset REFUSED_STREAM" ];
  t.c.sleep 11.;
  check "the others" t
    [ "1: 200"; "3: 200"; {|1: data "/10", the end|}; {|3: data "/10", the end|} ];
  request t 7 "/0";
  check "now there is room" t (answered 7 "/0")

(* The client has read the end of the first response. Its last bytes have left together with a
   part of another one, so the server is still writing them. [ends] says whether the first
   request has ended too. *)
let with_a_response_that_has_left ~limits ~ends fn =
  let respond ~sleep:_ (r : Application.request) =
    C.text (if r.target.path = "/long" then String.make 60_000 'x' else "ok")
  in
  (* This is all that the long response can send, so it does not end. *)
  let settings = [ Frame.Initial_window_size 1000 ] in
  with_client ~limits ~settings respond @@ fun t ->
  C.take_only t.c 500;
  (* Both at once, so that their responses leave together too. *)
  send t (fun out ->
    Frame.fields out ~stream:1 ~ends_stream:ends (encoded t (a_request ~meth:"POST" "/"));
    Frame.fields out ~stream:3 ~ends_stream:true (encoded t (a_request "/long")));
  Test_outbox.settle ();
  Alcotest.(check bool) "the first response has arrived" true
    (Test_responses.contains (C.received t.c) (data_frame ~ends:true 1 "ok"));
  fn t

let room_after_a_response () =
  let third_after name ~ends expected =
    with_a_response_that_has_left ~limits:{ patient with streams = 2 } ~ends @@ fun t ->
    request t 5 "/";
    Test_outbox.settle ();
    C.take t.c max_int;
    Alcotest.(check (list string)) name expected
      (List.filter (String.starts_with ~prefix:"5: ") (news t))
  in
  third_after "both sides are done" ~ends:true (answered 5 "ok");
  third_after "the client is not" ~ends:false [ "5: reset REFUSED_STREAM" ]

(* The stream is closed for both sides, though the request waits for the write. *)
let frames_after_a_response () =
  let after what write ~says ~ending =
    with_a_response_that_has_left ~limits:patient ~ends:true @@ fun t ->
    write t;
    Test_outbox.settle ();
    C.take t.c max_int;
    let is_about_the_other = String.starts_with ~prefix:"3: " in
    Alcotest.(check (list string)) what
      (answered 1 "ok" @ says)
      (List.filter (Fun.negate is_about_the_other) (news t));
    C.leave t.c;
    ignore (C.await_closed t.c : float);
    Alcotest.(check (slist string compare)) (what ^ ": how both have ended")
      [ ending; "GET /long 200 the client left" ] (C.endings t.c)
  in
  after "RST_STREAM" (fun t -> reset t 1) ~says:[] ~ending:"POST / 200 whole";
  after "DATA" (fun t -> data t 1 "a") ~says:[ "1: reset STREAM_CLOSED" ]
    ~ending:"POST / 200 whole";
  after "HEADERS" (fun t -> request t 1 "/") ~ending:"POST / 200 the client left"
    ~says:[ "0: going away after 3: STREAM_CLOSED" ]

(* The first body is not wanted any more when its end arrives. *)
let thousands_of_streams () =
  let respond ~sleep (r : Application.request) =
    if r.head.meth = `POST then ok ~sleep r else waits ~sleep r
  in
  with_client ~limits:{ patient with streams = 2000 } respond @@ fun t ->
  let ids first = List.init 1500 (fun i -> first + (2 * i)) in
  List.iter (fun id -> post t id) (ids 1);
  Alcotest.(check int) "a head, a body and a reset for each" (3 * 1500) (List.length (news t));
  fields t 1 [ "x-a", "b" ];
  check "what was on its way" t [];
  List.iter (fun id -> request t id "/100") (ids 3001);
  List.iter (reset t) (ids 3001);
  check "somebody leaves the page" t []

(* A handler that cleans up is still work, though its stream is gone. *)
let too_much_work () =
  let limits = { patient with streams = 2 } in
  let respond ~sleep r = Eio.Cancel.protect (fun () -> waits ~sleep r) in
  with_client ~limits respond @@ fun t ->
  List.iter (fun id -> request t id "/10"; reset t id) [ 1; 3; 5; 7 ];
  check "as many as there may be" t [];
  request t 9 "/10";
  check "one more" t [ "9: reset REFUSED_STREAM" ];
  t.c.sleep 11.;
  request t 11 "/0";
  check "now there is room" t (answered 11 "/0")

let burst = 1000
let per_second = 100

let floods () =
  with_client ~limits:patient waits @@ fun t ->
  let next = ref (-1) in
  let open_and_reset times =
    for _ = 1 to times do
      next := !next + 2;
      request t !next "/100";
      reset t !next;
      (* Its handler has to end, or there is too much work. *)
      Wire.settle ()
    done
  in
  (* The settings at the beginning count as well. *)
  open_and_reset (burst - 1);
  check "as when somebody leaves a page" t [];
  t.c.sleep 1.;
  open_and_reset (per_second - 1);
  check "a little more every second" t [];
  open_and_reset 10;
  Alcotest.(check bool) "but not more" true
    (match news t with
     | [ last ] ->
       String.starts_with last ~prefix:"0: going away after "
       && String.ends_with last ~suffix:": ENHANCE_YOUR_CALM"
     | _ -> false)

(* [once t stream] is little for a client, and work for the server. *)
let check_flood name ?(limits = patient) once =
  with_client ~limits waits @@ fun t ->
  let next = ref (-1) in
  let is_refused_after times =
    for _ = 1 to times do
      next := !next + 2;
      once t !next;
      Test_outbox.settle ()
    done;
    match List.rev (news t) with
    | last :: _ -> String.ends_with last ~suffix:": ENHANCE_YOUR_CALM"
    | [] -> false
  in
  Alcotest.(check bool) (name ^ ", often") false (is_refused_after (burst - 1));
  Alcotest.(check bool) (name ^ ", too often") true (is_refused_after 10)

let other_floods () =
  check_flood "wrong frames" (fun t id -> request t id "/100"; window t id 0);
  check_flood "frames for a request that is over" (fun t id ->
    request t id "/0";
    Test_outbox.settle ();
    data t id "a");
  check_flood "requests that break the rules" (fun t id -> fields t id [ ":method", "GET" ]);
  check_flood "more requests than allowed" ~limits:{ patient with streams = 1 } (fun t id ->
    request t id "/100")

let frames_without_content () =
  let check name ~last write =
    with_client ~limits:fixed_window echo (fun t ->
      write t;
      Alcotest.(check string) name
        (Fmt.str "0: going away after %d: ENHANCE_YOUR_CALM" last)
        (List.hd (List.rev (news t))))
  in
  check "DATA" ~last:1 (fun t ->
    post t 1;
    for _ = 1 to burst do data t 1 "" done);
  check "CONTINUATION" ~last:0 (fun t ->
    C.send t.c (Test_frame.frame "010100000001" "82");
    for _ = 1 to burst do C.send t.c (Test_frame.frame "090000000001" "") done);
  check "SETTINGS" ~last:0 (fun t ->
    for _ = 1 to burst do send t (fun out -> Frame.settings out []) done)

(* A client that asks for answers and reads none has to wait. *)
let answers_that_nobody_reads () =
  with_client ok @@ fun t ->
  C.take_only t.c 0;
  let ping = Test_frame.frame "060000000000" "3132333435363738" in
  let pings = String.concat "" (List.init 1000 (fun _ -> ping)) in
  for _ = 1 to 50 do C.send t.c pings done;
  Test_outbox.settle ();
  Alcotest.(check bool) "most of it is not read" true
    (t.c.bytes_read < 25 * String.length pings);
  C.take t.c max_int;
  let rec await_all before =
    Test_outbox.settle ();
    let now = String.length (C.received t.c) in
    if now > before then await_all now
  in
  await_all 0;
  Alcotest.(check int) "later it is" (50 * 1000) (List.length (Test_outbox.news t.c))

let idle () =
  let limits = { patient with idle = 20. } in
  with_client ~limits waits @@ fun t ->
  t.c.sleep 19.;
  request t 1 "/100";
  t.c.sleep 99.;
  check "a request takes its time" t [];
  t.c.sleep 2.;
  check "and is answered" t (answered 1 "/100");
  t.c.sleep 18.;
  check "the client may ask again" t [];
  t.c.sleep 3.;
  check "nobody does" t [ "0: going away after 1: NO_ERROR" ];
  check_closed "the end" (19. +. 100. +. 20. +. limits.close) t

(* It begins something and does not go on. *)
let half_a_frame () =
  let check_time_for name wire =
    with_client ~limits:{ patient with idle = 20. } ok @@ fun t ->
    C.send t.c wire;
    t.c.sleep 19.;
    check (name ^ ": there is still time") t [];
    t.c.sleep 2.;
    check (name ^ ": the end") t [ "0: going away after 0: NO_ERROR" ]
  in
  let request = Test_frame.frame "010500000001" "828684" in
  check_time_for "a part of a header" (String.sub request 0 2);
  check_time_for "a part of a frame" (String.sub request 0 (String.length request - 1));
  check_time_for "a part of the fields" (Test_frame.frame "010100000001" "82")

(* The request and the end of the time arrive together. The client has to know whether
   anybody has looked at its request. *)
let at_the_last_moment () =
  let limits = { patient with idle = 20. } in
  let time_is_over =
    with_client ~limits waits @@ fun t ->
    t.c.sleep 30.;
    fst (List.hd t.c.writes)
  in
  let going_away = "0: going away after 0: NO_ERROR" in
  let is_refused nanoseconds =
    with_client ~limits waits @@ fun t ->
    t.c.sleep (time_is_over -. t.c.now () +. (nanoseconds *. 1e-9));
    request t 1 "/0";
    let news = news t in
    let is_refused = news = [ "1: reset REFUSED_STREAM"; going_away ] in
    if not (is_refused || news = answered 1 "/0" || news = [ going_away ]) then
      Alcotest.failf "%g ns after the end: %s" nanoseconds (String.concat "; " news);
    is_refused
  in
  Alcotest.(check bool) "it was the same moment" true
    (List.mem true (List.map is_refused [ -2.; -1.; 0.; 1.; 2. ]))

(* -- a server that stops ---------------------------------------------- *)

let last_of_all = "0: going away after 2147483647: NO_ERROR"

let leaving () =
  with_client ~limits:patient waits @@ fun t ->
  request t 1 "/5";
  t.c.server_leaves ();
  check "the client does not know yet" t [];
  request t 3 "/0";
  check "with the next response" t (last_of_all :: answered 3 "/0");
  request t 5 "/0";
  check "what was on its way is served" t (answered 5 "/0");
  t.c.sleep 6.;
  check "and the others are" t (answered 1 "/5");
  t.c.sleep (patient.close +. 1.);
  check "then it is over" t [ "0: going away after 5: NO_ERROR" ]

let closing_by_hand () =
  let respond ~sleep:_ _ = C.text ~headers:C.close "bye" in
  with_client respond @@ fun t ->
  request t 1 "/";
  check "HTTP/2 has another word for it" t (last_of_all :: answered 1 "bye");
  t.c.sleep (Limits.default.close +. 1.);
  check "the end" t [ "0: going away after 1: NO_ERROR" ]

let finishing () =
  with_client ~limits:patient waits (fun t ->
    request t 1 "/0";
    check "a request" t (answered 1 "/0");
    t.c.finish ();
    check "between two requests" t [ "0: going away after 1: NO_ERROR" ];
    C.leave t.c;
    check_closed "at once" 0. t);
  with_client ~limits:patient waits (fun t ->
    request t 1 "/5";
    Test_outbox.settle ();
    t.c.finish ();
    check "the last one is known" t [ "0: going away after 1: NO_ERROR" ];
    request t 3 "/0";
    check "no more" t [ "3: reset REFUSED_STREAM" ];
    t.c.sleep 6.;
    check "the last response" t (answered 1 "/5" @ [ "0: going away after 1: NO_ERROR" ]));
  with_client ~limits:patient waits (fun t ->
    t.c.finish ();
    check "a new connection" t [ last_of_all ];
    request t 1 "/5";
    request t 3 "/0";
    check "may still begin" t (answered 3 "/0");
    t.c.sleep (patient.close +. 1.);
    check "but not for long" t [ "0: going away after 3: NO_ERROR" ];
    request t 5 "/0";
    check "no more here either" t [ "5: reset REFUSED_STREAM" ];
    t.c.sleep 3.;
    check "the last response here" t (answered 1 "/5" @ [ "0: going away after 3: NO_ERROR" ]));
  with_client ~limits:patient waits (fun t ->
    t.c.finish ();
    request t 1 "/1";
    t.c.sleep 1.5;
    check "it ends when its requests do" t
      ((last_of_all :: answered 1 "/1") @ [ "0: going away after 1: NO_ERROR" ]));
  with_client ~limits:patient waits (fun t ->
    t.c.finish ();
    t.c.sleep (patient.close +. 1.);
    check "or without any" t [ last_of_all; "0: going away after 0: NO_ERROR" ]);
  (* The first frame of a server has to be SETTINGS (§3.4). *)
  C.with_clients ~limits:patient ~secure:agreed
    (fun ~sw:_ -> waits)
    (fun connect ->
      (connect ()).finish ();
      let t = client (connect ()) in
      check "a connection that comes too late" t (greeting patient @ [ last_of_all ]);
      C.send t.c preface;
      send t (fun out -> Frame.settings out []);
      request t 1 "/0";
      check "has the same time" t
        ((acknowledged :: answered 1 "/0") @ [ "0: going away after 1: NO_ERROR" ]))

let the_client_leaves () =
  with_client ~limits:patient waits (fun t ->
    request t 1 "/100";
    Test_outbox.settle ();
    C.leave t.c;
    check_closed "at once" 0. t;
    Alcotest.(check (list string)) "how it ended" [ "GET /100 - the client left" ]
      (C.endings t.c));
  with_client ~limits:patient waits (fun t ->
    request t 1 "/100";
    Test_outbox.settle ();
    t.c.cancel ();
    ignore (C.await_closed t.c : float);
    Alcotest.(check (list string)) "a server that is cancelled" [ "GET /100 - stopped" ]
      (C.endings t.c))

(* The connection does not take what is written: that ends all of its streams. *)
let lost () =
  let limits = { patient with write = 10. } in
  with_client ~limits waits @@ fun t ->
  request t 1 "/100";
  Test_outbox.settle ();
  C.take_only t.c 0;
  request t 3 "/0";
  check_closed "when it has waited" 10. t;
  Alcotest.(check (list string)) "how it ended" [ "GET /0 200 stalled"; "GET /100 - stalled" ]
    (List.sort compare (C.endings t.c))

let either_version () =
  let begins fn = C.with_client ~http2:true ok fn in
  begins (fun c ->
    C.send c "P";
    C.send c "OST / HTTP/1.1\r\nHost: t\r\nConnection: close\r\n\r\n";
    ignore (C.await_closed c : float);
    Test_connection.check_answers "HTTP/1.1" [ (200, "ok") ] c);
  begins (fun c ->
    let t = client c in
    List.iter (C.send c) (Wire.split [ 1; 3; 20 ] preface);
    send t (fun out -> Frame.settings out []);
    request t 1 "/";
    check "HTTP/2" t (beginning Limits.default @ answered 1 "ok"));
  begins (fun c ->
    C.send c "PRI * HT";
    ignore (C.await_closed c : float);
    Test_connection.check_answers "half of a beginning"
      [ (408, "the head of the request did not arrive in time") ]
      c);
  begins (fun c ->
    Test_connection.check_time "nobody" Limits.default.idle (C.await_closed c);
    Alcotest.(check string) "and nothing for them" "" (C.received c))

(* -- anything a client may do ----------------------------------------- *)

(* A stream that the client has opened, or some number. *)
type which =
  | One_of_them of int
  | Number of int

type step =
  | Request of { path : string; ends : bool }  (* on the next stream *)
  | Trailers of { stream : which; ends : bool }
  | Data of { stream : which; size : int; ends : bool }
  | Reset of which
  | Window of { stream : which; size : int }
  | First_window of int
  | Bytes of { kind : int; flags : int; stream : which; payload : string }  (* some frame *)
  | Wait of float

let print_which ppf = function
  | One_of_them n -> Fmt.pf ppf "<%d>" n
  | Number n -> Fmt.int ppf n

let print_step = function
  | Request { path; ends } -> Fmt.str "request %s %b" path ends
  | Trailers { stream; ends } -> Fmt.str "trailers %a %b" print_which stream ends
  | Data { stream; size; ends } -> Fmt.str "data %a %d %b" print_which stream size ends
  | Reset stream -> Fmt.str "reset %a" print_which stream
  | Window { stream; size } -> Fmt.str "window %a %d" print_which stream size
  | First_window size -> Fmt.str "first window %d" size
  | Bytes { kind; flags; stream; payload } ->
    Fmt.str "frame %d %d %a %s" kind flags print_which stream payload
  | Wait seconds -> Fmt.str "wait %g" seconds

let steps =
  let open QCheck2.Gen in
  let number = map (fun n -> Number n) (int_range 0 30) in
  (* A wrong number ends most connections, so it does not come often. *)
  let which = Wire.mostly 30 (map (fun n -> One_of_them n) (int_range 0 30)) ~unusual:number in
  let request =
    let* path =
      Wire.one_of [ "/read"; "/ignore"; "/wait"; "/stream"; "/fail"; "/cut"; "wrong" ]
    and* ends = bool in
    pure (Request { path; ends })
  in
  let data =
    let* stream = which and* ends = bool in
    let* size = oneof [ int_range 0 20; int_range 0 Frame.max_size ] in
    pure (Data { stream; size; ends })
  in
  let trailers =
    let* stream = which and* ends = bool in
    pure (Trailers { stream; ends })
  in
  let window =
    let* stream = which and* size = oneof [ int_range 1 100_000; pure Frame.max_number ] in
    pure (Window { stream; size })
  in
  let window_for_all =
    map (fun size -> Window { stream = Number 0; size }) (int_range 1 100_000)
  in
  let first_window =
    map (fun size -> First_window size) (oneof [ int_range 0 10; int_range 0 100_000 ])
  in
  let wait = map (fun seconds -> Wait seconds) (float_range 0. 3.) in
  let bytes =
    let* kind = int_range 0 10 and* flags = int_range 0 255 and* stream = which in
    let* payload = list_size (int_range 0 20) (map (Fmt.str "%02x") (int_range 0 255)) in
    pure (Bytes { kind; flags; stream; payload = String.concat "" payload })
  in
  let step =
    Wire.mostly 30 ~unusual:bytes
      (oneof
         [
           request; request; data; data; trailers; map (fun stream -> Reset stream) which;
           window; window_for_all; first_window; wait;
         ])
  in
  let* first = request and* others = list_size (int_range 0 40) step in
  pure (first :: others)

(* What the client has got for a stream. *)
type progress =
  | Head_only
  | Whole
  | Was_reset

(* Reads the frames that the server has sent, and fails at one that may not come then. The
   result is what the client has got for each stream, and what the last GOAWAY says. *)
let follow frames =
  let streams = Hashtbl.create 16 and goes = ref None in
  let on ((stream, frame) : int * (Frame.t, Frame.error) result) =
    let becomes progress = Hashtbl.replace streams stream progress in
    match stream, frame, Hashtbl.find_opt streams stream with
    | 0, Ok (Going_away { last; code }), _ -> goes := Some (last, code)
    | 0, Ok (Settings_acknowledged | Ping_answered | Window _), _ -> ()
    | _, Ok (Fields { ends_stream; _ }), None ->
      becomes (if ends_stream then Whole else Head_only)
    | _, Ok (Data_of { ends_stream; _ }), Some Head_only -> if ends_stream then becomes Whole
    | _, Ok (Window _), (None | Some Head_only) -> ()
    | _, Ok (Reset _), (None | Some (Head_only | Whole)) -> becomes Was_reset
    | _, (Ok _ | Error _), _ ->
      QCheck2.Test.fail_reportf "a frame that may not come: %d: %s" stream
        (Test_frame.result frame)
  in
  List.iter on frames;
  Hashtbl.find_opt streams, !goes

let anything =
  let limits =
    { Limits.default with write = 5.; handler = 5.; body = 5.; body_rate = max_int; idle = 20.;
      streams = 4; window = 70_000 }
  in
  let respond ~sleep (r : Application.request) =
    match r.target.path with
    | "/read" -> C.text (Body.to_string r.body)
    | "/ignore" -> C.text (String.make 40_000 'y')
    | "/wait" -> sleep 2.; C.text "waited"
    | "/stream" -> C.stream (fun send -> for _ = 1 to 3 do send "part"; sleep 0.5 done)
    | "/cut" -> C.stream (fun send -> send "part"; failwith "a defect")
    | _ -> failwith "a defect"
  in
  (* The body, the handler, the response and the idle connection have a limit each. *)
  let until_all_is_over = 5. +. 5. +. 5. +. 20. +. 10. in
  let run steps =
    with_client ~limits respond @@ fun t ->
    let opened = ref 0 and given_up = ref [] in
    let number = function
      | One_of_them n when !opened > 0 -> (2 * (n mod !opened)) + 1
      | One_of_them n | Number n -> n
    in
    let take = function
      | Request { path; ends } ->
        incr opened;
        request t ((2 * !opened) - 1) path ~ends ~meth:"POST"
      | Trailers { stream; ends } -> fields t (number stream) ~ends [ "x-a", "b" ]
      | Data { stream; size; ends } -> data t (number stream) ~ends (String.make size 'x')
      | Reset stream ->
        given_up := number stream :: !given_up;
        reset t (number stream)
      | Window { stream; size } -> window t (number stream) size
      | First_window size -> send t (fun out -> Frame.settings out [ Initial_window_size size ])
      | Bytes { kind; flags; stream; payload } ->
        given_up := number stream :: !given_up;
        C.send t.c
          (Test_frame.frame (Fmt.str "%02x%02x%08x" kind flags (number stream)) payload)
      | Wait seconds -> t.c.sleep seconds
    in
    List.iter take steps;
    t.c.sleep until_all_is_over;
    Test_outbox.settle ();
    let ending_of, goes = follow (Test_outbox.news t.c) in
    let check_whole stream =
      match ending_of stream with
      | Some (Whole | Was_reset) -> ()
      | Some Head_only | None ->
        if not (List.mem stream !given_up) then
          QCheck2.Test.fail_reportf "stream %d has no end" stream
    in
    (match goes with
     | Some (last, Frame.No_error) ->
       List.iter
         (fun stream -> if stream <= last then check_whole stream)
         (List.init !opened (fun i -> (2 * i) + 1))
     (* The client has broken the rules. *)
     | Some (_, _) -> ()
     | None ->
       (* Only a connection that takes nothing ends without a word. *)
       if not (C.is_closed t.c) then QCheck2.Test.fail_report "the connection has no end");
    C.leave t.c;
    ignore (C.await_closed t.c : float);
    List.for_all
      (fun (_, (finished : Application.finished)) -> finished.ending <> Stopped)
      t.c.finished
  in
  QCheck2.Test.make ~name:"whatever a client does" ~count:500
    ~print:(QCheck2.Print.list print_step) steps run

let tests =
  [
    Alcotest.test_case "the beginning" `Quick beginnings;
    Alcotest.test_case "a request in pieces" `Quick in_pieces;
    Alcotest.test_case "responses" `Quick responses;
    Alcotest.test_case "what a handler sees" `Quick what_a_handler_sees;
    Alcotest.test_case "bodies" `Quick bodies;
    Alcotest.test_case "padding" `Quick padding;
    Alcotest.test_case "trailers that are too long" `Quick long_trailers;
    Alcotest.test_case "a gigabyte" `Slow a_gigabyte;
    Alcotest.test_case "a body after the end" `Quick body_after_the_end;
    Alcotest.test_case "a send after the end" `Quick send_after_the_end;
    Alcotest.test_case "work that goes on" `Quick forks;
    Alcotest.test_case "a handler that takes too long" `Quick slow_handler;
    Alcotest.test_case "a writer that takes too long" `Quick slow_writer;
    Alcotest.test_case "a body larger than the windows" `Quick large_body;
    Alcotest.test_case "many requests at the same time" `Quick at_the_same_time;
    Alcotest.test_case "windows of the client" `Quick windows;
    Alcotest.test_case "a client that resets a stream" `Quick resets;
    Alcotest.test_case "a client that is gone already" `Quick gone_before_its_turn;
    Alcotest.test_case "failures of the application" `Quick failures;
    Alcotest.test_case "malformed requests" `Quick malformed;
    Alcotest.test_case "errors of one stream" `Quick errors_of_a_stream;
    Alcotest.test_case "a response before the end of the request" `Quick answers_before_the_end;
    Alcotest.test_case "errors of the connection" `Quick errors_of_the_connection;
    Alcotest.test_case "fields in several frames" `Quick fields_in_pieces;
    Alcotest.test_case "too many streams" `Quick too_many_streams;
    Alcotest.test_case "room after a response" `Quick room_after_a_response;
    Alcotest.test_case "frames after a response" `Quick frames_after_a_response;
    Alcotest.test_case "thousands of streams" `Quick thousands_of_streams;
    Alcotest.test_case "handlers without a stream" `Quick too_much_work;
    Alcotest.test_case "floods" `Quick floods;
    Alcotest.test_case "other floods" `Quick other_floods;
    Alcotest.test_case "frames without content" `Quick frames_without_content;
    Alcotest.test_case "answers that nobody reads" `Quick answers_that_nobody_reads;
    Alcotest.test_case "an idle connection" `Quick idle;
    Alcotest.test_case "half a frame" `Quick half_a_frame;
    Alcotest.test_case "a request at the last moment" `Quick at_the_last_moment;
    Alcotest.test_case "a server that will stop" `Quick leaving;
    Alcotest.test_case "a handler that closes the connection" `Quick closing_by_hand;
    Alcotest.test_case "a server that stops" `Quick finishing;
    Alcotest.test_case "a client that leaves" `Quick the_client_leaves;
    Alcotest.test_case "a client that takes nothing" `Quick lost;
    Alcotest.test_case "either version" `Quick either_version;
    QCheck_alcotest.to_alcotest anything;
  ]
