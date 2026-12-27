module Client = Test_client
module Frame = Kirin_http.Frame
module Outbox = Kirin_http.Outbox
module Output = Kirin_http.Output
module Timers = Kirin_http.Timers

(* [fn] gets a client, and an outbox whose frames go to it. The client has [limit] seconds
   to open a window. *)
let with_outbox ?(limit = 10.) fn =
  Eio_mock.Backend.run_full @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let timers = Timers.create ~sw ~tick:0.1 (Eio.Stdenv.mono_clock env) in
  let client = Client.create (Kirin_testing.create ~sw ~env ()) in
  let output = Output.create ~timers ~slices:(Output.slices ()) ~limit client.flow in
  fn ~sw client (Outbox.create ~sw ~timers ~limit output)

(* The frames that the client got since the last time, each with its stream. *)
let news client =
  let bytes = Client.news client in
  let rec frames from =
    if from = String.length bytes then []
    else begin
      let header = Frame.header (Cstruct.of_string (String.sub bytes from Frame.header_size)) in
      let size = Frame.header_size + header.length in
      let _, frame = Test_frame.read (String.sub bytes from size) in
      (header.stream, frame) :: frames (from + size)
    end
  in
  frames 0

let show (stream, frame) =
  match frame with
  | Ok (Frame.Data_of { data; ends_stream }) when Cstruct.length data > 30 ->
    Fmt.str "%d: %d bytes%s" stream (Cstruct.length data)
      (if ends_stream then ", the end" else "")
  | Ok _ | Error _ -> Fmt.str "%d: %s" stream (Test_frame.result frame)

let check name client expected =
  Client.settle client;
  Alcotest.(check (list string)) name expected (List.map show (news client))

let failure : Output.failure -> string = function
  | Stalled -> "stalled"
  | Lost _ -> "lost"
  | Interrupted -> "interrupted"

let outcome fn =
  match fn () with
  | () -> "done"
  | exception Output.Failed reason -> failure reason

(* Runs [fn] in a fiber of its own. The result says what has become of it. *)
let begins ~sw fn =
  let state = ref "waits" in
  Eio.Fiber.fork ~sw (fun () -> state := outcome fn);
  state

let sends ~sw ?(ends = true) stream data =
  begins ~sw (fun () -> Outbox.send stream ~ends data)

let check_state client name expected state =
  Client.settle client;
  Alcotest.(check string) name expected !state

let check_allowed = Test_frame.check_allowed

let first_window outbox size =
  check_allowed "the first window" (Outbox.apply outbox [ Initial_window_size size ])

let xs length = String.make length 'x'
let status_200 = [ ":status", "200" ]

let responses () =
  with_outbox @@ fun ~sw client outbox ->
  let stream = Outbox.open_stream outbox 1 in
  Outbox.head stream ~ends:false status_200;
  let first = sends ~sw ~ends:false stream "abc" in
  check "the head and the first bytes" client [ {|1: fields "\136"|}; {|1: data "abc"|} ];
  Alcotest.(check int) "are written together" 1 (List.length (Client.writes client));
  check_state client "sent" "done" first;
  Outbox.send stream ~ends:false "";
  check "nothing" client [];
  Alcotest.(check bool) "that was not the end" false (Outbox.has_ended stream);
  Outbox.send stream ~ends:true "def";
  check "the last bytes" client [ {|1: data "def", the end|} ];
  Alcotest.(check bool) "but this was" true (Outbox.has_ended stream);
  Alcotest.(check int) "bytes" ((3 * Frame.header_size) + 1 + 6) (Outbox.sent stream);
  let other = Outbox.open_stream outbox 3 in
  Outbox.head other ~ends:false status_200;
  Outbox.send other ~ends:true "";
  check "an end without bytes" client [ {|3: fields "\136"|}; {|3: data "", the end|} ];
  let last = Outbox.open_stream outbox 5 in
  Outbox.head last ~ends:true status_200;
  Outbox.flush outbox;
  check "a head alone" client [ {|5: fields "\136", the end|} ];
  Alcotest.(check bool) "is a whole response" true (Outbox.has_ended last);
  Client.take_only client 0;
  let next = Outbox.open_stream outbox 7 in
  Outbox.head next ~ends:false status_200;
  let waiting = sends ~sw ~ends:false next "" in
  check_state client "no data waits for the head" "waits" waiting;
  Client.take_only client 100;
  check_state client "which has left" "done" waiting;
  check "the head" client [ {|7: fields "\136"|} ]

(* A buffer that is a bit too short for all would need one more write. *)
let leaves_together =
  QCheck2.Test.make ~name:"what is ready leaves in one write" ~count:300
    ~print:QCheck2.Print.(list int)
    QCheck2.Gen.(list_size (int_range 1 20) (oneof [ int_range 0 200; int_range 0 3000 ]))
    (fun sizes ->
      with_outbox @@ fun ~sw client outbox ->
      let states =
        List.mapi
          (fun i size ->
            let stream = Outbox.open_stream outbox ((2 * i) + 1) in
            Outbox.head stream ~ends:false status_200;
            sends ~sw stream (xs size))
          sizes
      in
      Client.settle client;
      List.for_all (fun state -> !state = "done") states
      && List.length (Client.writes client) = 1)

let turns () =
  with_outbox @@ fun ~sw client outbox ->
  check_allowed "enough for all" (Outbox.allow outbox 1_000_000);
  let states =
    List.init 3 (fun i ->
      sends ~sw (Outbox.open_stream outbox ((2 * i) + 1)) (xs 40_000))
  in
  check "one after another" client
    [
      "1: 16384 bytes"; "3: 16384 bytes"; "5: 16384 bytes"; "1: 16348 bytes";
      "3: 16384 bytes"; "5: 16384 bytes"; "1: 7268 bytes, the end";
      "3: 7232 bytes, the end"; "5: 7232 bytes, the end";
    ];
  List.iter (check_state client "all of them" "done") states

let two_at_once () =
  with_outbox @@ fun ~sw client outbox ->
  first_window outbox 3;
  let stream = Outbox.open_stream outbox 1 in
  let first = sends ~sw ~ends:false stream "abcd" in
  let second = sends ~sw stream "efgh" in
  check "a part of the first" client [ {|1: data "abc"|} ];
  check_allowed "more" (Outbox.allow_stream stream 100);
  check "the rest of it, and then the second" client
    [ {|1: data "d"|}; {|1: data "efgh", the end|} ];
  check_state client "the first" "done" first;
  check_state client "the second" "done" second

(* RFC 9113 §6.9.2 *)
let window_of_a_stream () =
  with_outbox @@ fun ~sw client outbox ->
  first_window outbox 3;
  let stream = Outbox.open_stream outbox 1 in
  let state = sends ~sw stream "abcdefgh" in
  check "as much as the window lets" client [ {|1: data "abc"|} ];
  check_allowed "two more" (Outbox.allow_stream stream 2);
  check "two more" client [ {|1: data "de"|} ];
  first_window outbox 2;
  check_allowed "from -1 to 0" (Outbox.allow_stream stream 1);
  check "nothing for a window that is not open" client [];
  check_allowed "to 1" (Outbox.allow_stream stream 1);
  check "one more" client [ {|1: data "f"|} ];
  check_state client "not all of it" "waits" state;
  first_window outbox 100;
  check "the rest" client [ {|1: data "gh", the end|} ];
  check_state client "all of it" "done" state;
  let _ = sends ~sw (Outbox.open_stream outbox 3) (xs 150) in
  check "a new stream begins with the last one" client [ "3: 100 bytes" ];
  check_allowed "enough" (Outbox.apply outbox [ Initial_window_size 1000 ]);
  check "and follows it later" client [ "3: 50 bytes, the end" ]

let window_of_the_connection () =
  with_outbox @@ fun ~sw client outbox ->
  first_window outbox 100_000;
  let long = sends ~sw (Outbox.open_stream outbox 1) (xs 60_000) in
  let short = sends ~sw (Outbox.open_stream outbox 3) (xs 10_000) in
  check "65,535 bytes" client
    [
      "1: 16384 bytes"; "3: 10000 bytes, the end"; "1: 16384 bytes"; "1: 16384 bytes";
      "1: 6339 bytes"; "1: 44 bytes";
    ];
  check_state client "the short one" "done" short;
  check_state client "the long one" "waits" long;
  Outbox.add outbox (fun out -> Frame.ping_answered out "abcdefgh");
  Outbox.head (Outbox.open_stream outbox 5) ~ends:true status_200;
  check "what needs no window" client [ "0: ping answered"; {|5: fields "\136", the end|} ];
  check_allowed "more" (Outbox.allow outbox 5_000);
  check "the rest" client [ "1: 4465 bytes, the end" ];
  check_state client "the long one" "done" long

let as_slow_as_the_client () =
  with_outbox @@ fun ~sw client outbox ->
  let stream = Outbox.open_stream outbox 1 in
  Client.take_only client (Frame.header_size + 3);
  let state = sends ~sw stream "abcdef" in
  check_state client "a half is with the client" "waits" state;
  Client.take_only client 1000;
  check_state client "all of it" "done" state;
  check "all of it" client [ {|1: data "abcdef", the end|} ];
  Client.take_only client 0;
  Outbox.add outbox (fun out -> Frame.ping_answered out "abcdefgh");
  Alcotest.(check int) "what waits" 17 (Outbox.waiting outbox);
  let flush = begins ~sw (fun () -> Outbox.flush outbox) in
  check_state client "nothing is with the client" "waits" flush;
  Outbox.add outbox (fun out -> Frame.ping_answered out "ijklmnop");
  Client.take_only client 17;
  check_state client "what was there first" "done" flush;
  Alcotest.(check int) "what waits then" 17 (Outbox.waiting outbox);
  Client.take_only client 17;
  Outbox.flush outbox;
  Alcotest.(check int) "nothing waits" 0 (Outbox.waiting outbox);
  Outbox.flush outbox

let is_failed outbox = Eio.Promise.is_resolved (Outbox.failed outbox)

let a_window_that_stays_closed () =
  with_outbox @@ fun ~sw client outbox ->
  first_window outbox 3;
  let stream = Outbox.open_stream outbox 1 and other = Outbox.open_stream outbox 3 in
  let state = sends ~sw stream "abcdef" in
  client.sleep 9.;
  check_state client "there is still time" "waits" state;
  Alcotest.(check (option string)) "nothing has failed" None
    (Option.map failure (Outbox.failure stream));
  client.sleep 2.;
  check_state client "too late" "stalled" state;
  Alcotest.(check (option string)) "the stream has failed" (Some "stalled")
    (Option.map failure (Outbox.failure stream));
  check_state client "that is final" "stalled" (sends ~sw stream "g");
  Alcotest.(check string) "for the head as well" "stalled"
    (outcome (fun () -> Outbox.head stream ~ends:true status_200));
  check_state client "the other stream" "done" (sends ~sw other "abc");
  Alcotest.(check bool) "the connection goes on" false (is_failed outbox)

(* Opens the window of [stream] every [seconds] by [bytes] as long as somebody waits, and
   counts how often. *)
let rec opens (client : Client.t) stream state ~every:seconds bytes =
  client.sleep seconds;
  Client.settle client;
  if !state <> "waits" then 0
  else begin
    check_allowed "a step" (Outbox.allow_stream stream bytes);
    Client.settle client;
    1 + opens client stream state ~every:seconds bytes
  end

let a_window_in_small_steps () =
  with_outbox @@ fun ~sw client outbox ->
  check_allowed "enough" (Outbox.allow outbox 1_000_000);
  first_window outbox 1;
  let stream = Outbox.open_stream outbox 1 in
  let state = sends ~sw stream (xs 100) in
  Alcotest.(check int) "steps in 10 seconds" 3 (opens client stream state ~every:3. 1);
  check_state client "the time was not for every step" "stalled" state;
  first_window outbox 20_000;
  let other = Outbox.open_stream outbox 3 in
  let start = client.now () in
  let state = sends ~sw other (xs 200_000) in
  Alcotest.(check int) "larger steps" 9 (opens client other state ~every:2. 20_000);
  check_state client "every 64 KiB have their own time" "done" state;
  Alcotest.(check bool) "more than 10 seconds" true (client.now () -. start > 15.)

let a_connection_whose_window_stays_closed () =
  with_outbox @@ fun ~sw client outbox ->
  let streams = List.init 2 (fun i -> Outbox.open_stream outbox ((2 * i) + 1)) in
  let states = List.map (fun stream -> sends ~sw stream (xs 50_000)) streams in
  client.sleep 9.;
  Alcotest.(check bool) "there is still time" false (is_failed outbox);
  client.sleep 2.;
  List.iter (check_state client "all streams" "stalled") states;
  Alcotest.(check string) "the connection" "stalled"
    (failure (Eio.Promise.await (Outbox.failed outbox)));
  Alcotest.(check string) "flush" "stalled" (outcome (fun () -> Outbox.flush outbox));
  check_state client "a new stream" "stalled" (sends ~sw (Outbox.open_stream outbox 5) "abc")

(* Then nobody waits for the window of the connection any more. *)
let closed_before_its_turn () =
  with_outbox @@ fun ~sw client outbox ->
  first_window outbox 100_000;
  let stream = Outbox.open_stream outbox 1 in
  let state = sends ~sw stream (xs 70_000) in
  check_state client "it waits for the window" "waits" state;
  Outbox.close stream (Lost Exit);
  check_state client "closed" "lost" state;
  let other = Outbox.open_stream outbox 3 in
  Wire.interrupt (fun () -> Outbox.send other ~ends:true "abc");
  client.sleep 60.;
  Alcotest.(check bool) "the connection goes on" false (is_failed outbox);
  Outbox.forget stream;
  check_allowed "more" (Outbox.allow outbox 100);
  ignore (news client);
  check_state client "another send" "done" (sends ~sw other "def");
  check "alone" client [ {|3: data "def", the end|} ]

let a_lost_connection () =
  with_outbox @@ fun ~sw client outbox ->
  Client.take_only client 0;
  let on_the_way = sends ~sw (Outbox.open_stream outbox 1) "abc" in
  Client.settle client;
  let other = Outbox.open_stream outbox 3 in
  let next = sends ~sw other "def" in
  Outbox.head (Outbox.open_stream outbox 5) ~ends:true status_200;
  let flush = begins ~sw (fun () -> Outbox.flush outbox) in
  check_state client "nobody takes it" "waits" on_the_way;
  Client.break client;
  check_state client "all its bytes were on the way" "lost" on_the_way;
  check_state client "none of them was" "lost" next;
  check_state client "flush" "lost" flush;
  check_state client "later" "lost" (sends ~sw other "ghi");
  Alcotest.(check string) "the connection" "lost"
    (failure (Eio.Promise.await (Outbox.failed outbox)))

let cancelled () =
  with_outbox @@ fun ~sw client outbox ->
  first_window outbox 0;
  let stream = Outbox.open_stream outbox 1 in
  Wire.interrupt (fun () -> Outbox.send stream ~ends:false "abc");
  check_allowed "open" (Outbox.allow_stream stream 5);
  let state = sends ~sw ~ends:false stream "def" in
  check "nothing of it had left" client [ {|1: data "def"|} ];
  check_state client "so others can follow" "done" state;
  Wire.interrupt (fun () -> Outbox.send stream ~ends:false "ghi");
  check "a part had left" client [ {|1: data "gh"|} ];
  check_state client "so nothing can follow" "interrupted" (sends ~sw stream "jkl");
  client.sleep 60.;
  Alcotest.(check bool) "the connection goes on" false (is_failed outbox)

let largest_window () =
  with_outbox @@ fun ~sw:_ _ outbox ->
  let most = Frame.max_number - Frame.default_window in
  let stream = Outbox.open_stream outbox 1 in
  check_allowed "the largest" (Outbox.allow outbox most);
  check_allowed "one more" (Outbox.allow outbox 1) ~expected:"connection: FLOW_CONTROL_ERROR";
  check_allowed "the largest of a stream" (Outbox.allow_stream stream most);
  check_allowed "one more for a stream" (Outbox.allow_stream stream 1)
    ~expected:"stream: FLOW_CONTROL_ERROR";
  check_allowed "only the last value counts"
    (Outbox.apply outbox
       [ Initial_window_size Frame.max_number; Initial_window_size Frame.default_window ]);
  check_allowed "one more for all streams"
    (Outbox.apply outbox [ Initial_window_size (Frame.default_window + 1) ])
    ~expected:"connection: FLOW_CONTROL_ERROR"

let other_settings () =
  with_outbox @@ fun ~sw:_ client outbox ->
  check_allowed "settings"
    (Outbox.apply outbox
       [
         Header_table_size 0; Enable_push true; Max_concurrent_streams 1; Max_frame_size 20_000;
         Max_header_list_size 10;
       ]);
  Outbox.head (Outbox.open_stream outbox 1) ~ends:true status_200;
  check "the next head begins with the size of the table" client
    [ {|1: fields " \136", the end|} ]

let another_domain () =
  with_outbox @@ fun ~sw:_ client outbox ->
  let stream = Outbox.open_stream outbox 1 in
  let refuses name fn =
    let said =
      Domain.join
        (Domain.spawn (fun () ->
           match fn () with
           | () -> "done"
           | exception Invalid_argument why -> why))
    in
    Alcotest.(check string) name "Kirin_http: a connection is used in another domain than its own"
      said
  in
  refuses "a head" (fun () -> Outbox.head stream ~ends:false status_200);
  refuses "data" (fun () -> Outbox.send stream ~ends:true "abc");
  refuses "a turn" (fun () -> Outbox.await_turn stream);
  check "nothing was sent" client []

(* -- Turns to make data ------------------------------------------------------- *)

(* So many streams whose data are somewhere else, such as in a file. Each has a fiber that
   waits for its turn, says so, and sends [data] then. *)
let with_askers ?first count data fn =
  with_outbox @@ fun ~sw client outbox ->
  check_allowed "for all together" (Outbox.allow outbox 1_000_000);
  Option.iter (first_window outbox) first;
  let made = ref [] in
  let streams = Array.init count (fun i -> Outbox.open_stream outbox ((2 * i) + 1)) in
  let ask i =
    begins ~sw (fun () ->
      Outbox.await_turn streams.(i);
      made := i :: !made;
      Outbox.send streams.(i) ~ends:true data)
  in
  let check_made name expected =
    Client.settle client;
    Alcotest.(check (list int)) name expected (List.rev !made)
  in
  Client.take_only client 0;
  fn ~sw client outbox streams ~ask ~check_made

let one_after_another () =
  with_askers 7 (xs 20_000) @@ fun ~sw:_ client _ _ ~ask ~check_made ->
  let states = List.init 7 ask in
  check_made "a few have made their data, and the client takes nothing" [ 0; 1; 2; 3 ];
  (* The first slice has 16 KiB of each, so the second one has the rest. *)
  Client.take_only client Output.slice_size;
  check_made "the next ones do while the last bytes leave" [ 0; 1; 2; 3; 4; 5; 6 ];
  check_state client "which are not there yet" "waits" (List.hd states);
  Client.take_only client max_int;
  List.iter (check_state client "in the end all are" "done") states

(* A client that has stopped four downloads still gets the fifth. *)
let streams_that_are_stopped () =
  with_askers ~first:0 5 "abc" @@ fun ~sw:_ client outbox streams ~ask ~check_made ->
  Client.take_only client max_int;
  let states = List.init 5 ask in
  check_made "nothing could be sent" [];
  Alcotest.(check bool) "it is not the turn of the last one" false (Outbox.is_its_turn streams.(4));
  check_allowed "open" (Outbox.allow_stream streams.(4) 10);
  check_made "the last one can go on" [ 4 ];
  check_state client "it is whole" "done" (List.nth states 4);
  client.sleep 9.;
  check_state client "there is still time for the others" "waits" (List.hd states);
  client.sleep 2.;
  List.iteri (fun i state -> if i < 4 then check_state client "too late" "stalled" state) states;
  Alcotest.(check bool) "the connection goes on" false (is_failed outbox)

let stopped_in_the_middle () =
  with_askers ~first:2 6 "abc" @@ fun ~sw:_ client _ streams ~ask ~check_made ->
  Client.take_only client max_int;
  let states = List.init 6 ask in
  check_made "nobody waits for those who wait for the client" [ 0; 1; 2; 3; 4; 5 ];
  List.iter (check_state client "a part has left" "waits") states;
  Array.iter (fun stream -> check_allowed "open" (Outbox.allow_stream stream 10)) streams;
  List.iter (check_state client "all of it" "done") states

(* What ends a turn: [how] does that with the one of the first stream. *)
let ends_of_a_turn () =
  let ends name how =
    with_askers 6 "" @@ fun ~sw client _ streams ~ask:_ ~check_made:_ ->
    for i = 0 to 3 do Outbox.await_turn streams.(i) done;
    Outbox.await_turn streams.(0);
    let next = begins ~sw (fun () -> Outbox.await_turn streams.(4)) in
    check_state client (name ^ ": all turns are taken") "waits" next;
    how ~sw client streams;
    check_state client (name ^ ": one is free") "done" next;
    Alcotest.(check bool) (name ^ ": and only one") false (Outbox.is_its_turn streams.(5))
  in
  ends "the end of the stream" (fun ~sw:_ _ streams -> Outbox.close streams.(0) (Lost Exit));
  ends "data that are on the way" (fun ~sw _ streams ->
    ignore (sends ~sw streams.(0) "abc" : string ref));
  ends "a send that is cancelled before that" (fun ~sw client streams ->
    (* Nobody takes this, so nothing else gets on the way. *)
    let (_ : string ref) = sends ~sw streams.(5) "abc" in
    Client.settle client;
    Wire.interrupt (fun () -> Outbox.send streams.(0) ~ends:true "abc"))

let asks_that_are_cancelled () =
  with_askers 6 "abc" @@ fun ~sw:_ _ _ streams ~ask ~check_made ->
  for i = 0 to 3 do Outbox.await_turn streams.(i) done;
  Wire.interrupt (fun () -> Outbox.await_turn streams.(4));
  let (_ : string ref) = ask 5 in
  Outbox.close streams.(0) (Lost Exit);
  check_made "the next one has the turn" [ 5 ];
  Outbox.close streams.(1) (Lost Exit);
  Alcotest.(check bool) "who asks again gets one too" true (Outbox.is_its_turn streams.(4));
  Outbox.await_turn streams.(4)

(* What is in the memory already needs no turn, and leaves no less room for the others. *)
let texts_take_no_turn () =
  with_askers 6 "abc" @@ fun ~sw client _ streams ~ask ~check_made ->
  let texts = List.init 5 (fun i -> sends ~sw streams.(i) (xs 100_000)) in
  List.iter (check_state client "nobody takes them" "waits") texts;
  let (_ : string ref) = ask 5 in
  check_made "it is the turn of the one who asks" [ 5 ]

let asks_that_fail () =
  with_askers 6 "abc" @@ fun ~sw client _ streams ~ask ~check_made ->
  for i = 0 to 3 do Outbox.await_turn streams.(i) done;
  let closed = ask 4 and lost = ask 5 in
  check_state client "it waits" "waits" closed;
  Outbox.close streams.(4) Stalled;
  check_state client "its stream has failed" "stalled" closed;
  check_state client "that is final" "stalled" (ask 4);
  let (_ : string ref) = sends ~sw streams.(0) (xs 100_000) in
  Client.settle client;
  Client.break client;
  check_state client "the connection is lost" "lost" lost;
  check_made "nobody makes data for it" []

(* Whatever a client does with its windows, it gets no more than it lets, gets all that it
   lets, and in the end every body is whole. *)

type step =
  | Allow of int
  | Allow_stream of int * int
  | First_window of int

let show_step = function
  | Allow n -> Fmt.str "allow %d" n
  | Allow_stream (i, n) -> Fmt.str "allow %d for stream %d" n i
  | First_window n -> Fmt.str "first window %d" n

(* Sends [data] in blocks of [size] bytes, each when it is its turn. *)
let sends_in_turns ~sw stream data ~size =
  begins ~sw (fun () ->
    let rec from at =
      Outbox.await_turn stream;
      let n = min size (String.length data - at) in
      let ends = at + n = String.length data in
      Outbox.send stream ~ends (String.sub data at n);
      if not ends then from (at + n)
    in
    from 0)

(* A stream as the client sees it. *)
type seen = {
  out : Outbox.stream;
  data : string;
  state : string ref;
  mutable window : int;
  got : Buffer.t;
  mutable is_whole : bool;
}

let any_windows =
  let open QCheck2.Gen in
  let bytes = oneof [ int_range 1 10; int_range 1 70_000 ] in
  let step =
    oneof
      [
        map (fun n -> Allow n) bytes;
        map2 (fun i n -> Allow_stream (i, n)) (int_range 0 7) bytes;
        map (fun n -> First_window n) (oneof [ int_range 0 10; int_range 0 100_000 ]);
      ]
  in
  let length = oneof [ int_range 0 20; int_range 0 100_000 ] in
  (* As a text, or in blocks of this size. *)
  let block = option (int_range 20_000 70_000) in
  QCheck2.Test.make ~name:"whatever the windows do" ~count:300
    ~print:QCheck2.Print.(pair (list (pair int (option int))) (list show_step))
    (pair (list_size (int_range 1 8) (pair length block)) (list_size (int_range 0 20) step))
    (fun (bodies, steps) ->
      with_outbox ~limit:infinity @@ fun ~sw client outbox ->
      let connection = ref Frame.default_window and first = ref Frame.default_window in
      let id i = (2 * i) + 1 in
      let streams =
        bodies
        |> List.mapi (fun i (length, block) ->
             let out = Outbox.open_stream outbox (id i) in
             let data = String.init length (fun j -> Char.chr ((j + (7 * i)) land 0xff)) in
             let state =
               match block with
               | None -> sends ~sw out data
               | Some size -> sends_in_turns ~sw out data ~size
             in
             { out; data; state; window = !first; got = Buffer.create 100; is_whole = false })
        |> Array.of_list
      in
      let require condition what = if not condition then QCheck2.Test.fail_report what in
      let look () =
        Client.settle client;
        List.iter
          (fun (stream, frame) ->
            let seen = streams.(stream / 2) in
            match frame with
            | Ok (Frame.Data_of { data; ends_stream }) ->
              let n = Cstruct.length data in
              require (not seen.is_whole) "something follows the end";
              require (n <= max 0 !connection) "more than the connection lets";
              require (n <= max 0 seen.window) "more than the stream lets";
              connection := !connection - n;
              seen.window <- seen.window - n;
              Buffer.add_string seen.got (Cstruct.to_string data);
              seen.is_whole <- ends_stream
            | Ok _ | Error _ -> QCheck2.Test.fail_report "a frame that is no data")
          (news client);
        Array.iter
          (fun seen ->
            require
              (seen.is_whole || !connection <= 0 || seen.window <= 0)
              "it waits for nothing";
            require (seen.is_whole = (!(seen.state) = "done")) "send returns at another time")
          streams
      in
      let run = function
        | Allow n ->
          connection := !connection + n;
          check_allowed "the connection" (Outbox.allow outbox n)
        | Allow_stream (i, n) ->
          let seen = streams.(i mod Array.length streams) in
          seen.window <- seen.window + n;
          check_allowed "a stream" (Outbox.allow_stream seen.out n)
        | First_window n ->
          Array.iter (fun seen -> seen.window <- seen.window + n - !first) streams;
          first := n;
          first_window outbox n
      in
      look ();
      List.iter (fun step -> run step; look ()) steps;
      let enough = 10_000_000 in
      run (Allow enough);
      Array.iteri (fun i _ -> run (Allow_stream (i, enough))) streams;
      look ();
      Array.for_all (fun seen -> seen.is_whole && Buffer.contents seen.got = seen.data) streams)

let tests =
  [
    Alcotest.test_case "responses" `Quick responses;
    QCheck_alcotest.to_alcotest leaves_together;
    Alcotest.test_case "turns" `Quick turns;
    Alcotest.test_case "two at once" `Quick two_at_once;
    Alcotest.test_case "the window of a stream" `Quick window_of_a_stream;
    Alcotest.test_case "the window of the connection" `Quick window_of_the_connection;
    Alcotest.test_case "as slow as the client" `Quick as_slow_as_the_client;
    Alcotest.test_case "a window that stays closed" `Quick a_window_that_stays_closed;
    Alcotest.test_case "a window in small steps" `Quick a_window_in_small_steps;
    Alcotest.test_case "a connection whose window stays closed" `Quick
      a_connection_whose_window_stays_closed;
    Alcotest.test_case "closed before its turn" `Quick closed_before_its_turn;
    Alcotest.test_case "a lost connection" `Quick a_lost_connection;
    Alcotest.test_case "cancelled" `Quick cancelled;
    Alcotest.test_case "the largest window" `Quick largest_window;
    Alcotest.test_case "other settings" `Quick other_settings;
    Alcotest.test_case "another domain" `Quick another_domain;
    Alcotest.test_case "turns: one after another" `Quick one_after_another;
    Alcotest.test_case "turns: streams that are stopped" `Quick streams_that_are_stopped;
    Alcotest.test_case "turns: stopped in the middle" `Quick stopped_in_the_middle;
    Alcotest.test_case "turns: ends" `Quick ends_of_a_turn;
    Alcotest.test_case "turns: asks that are cancelled" `Quick asks_that_are_cancelled;
    Alcotest.test_case "turns: texts take none" `Quick texts_take_no_turn;
    Alcotest.test_case "turns: asks that fail" `Quick asks_that_fail;
    QCheck_alcotest.to_alcotest any_windows;
  ]
