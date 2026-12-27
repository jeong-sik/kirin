(* What a server has taken on for all of its clients together, and what follows from that. *)

module C = Test_client
module H = Test_http2
module Application = Kirin_http.Application
module Body = Kirin_http.Body
module Frame = Kirin_http.Frame
module Limits = Kirin_http.Limits
module Load = Kirin_http.Load
module Output = Kirin_http.Output
module Response = Kirin_http.Response
module Unsent = Kirin_http.Unsent

let check_load name ?(requests = 0) ?(unsent = 0) load =
  Alcotest.(check (pair int int)) (name ^ ": requests, and bytes that wait") (requests, unsent)
    (Load.requests load, Load.unsent load)

(* [fn ()], while somebody else waits for so many bytes. *)
let while_others_wait load bytes fn = Load.while_kept load [ String.make bytes 'x' ] fn

(* A client with HTTP/2 that wants nothing but heads. *)
let zero_window = [ Frame.Initial_window_size 0 ]

(* -- The numbers ------------------------------------------------------------- *)

let limits_that_make_no_sense () =
  List.iter
    (fun (requests, unsent) ->
      match Load.create ~requests ~unsent with
      | (_ : Load.t) -> Alcotest.failf "%d requests and %d bytes" requests unsent
      | exception Invalid_argument _ -> ())
    [ (0, 1); (-1, 1); (1, 0); (1, -1) ]

let room_for_requests () =
  let load = Load.create ~requests:2 ~unsent:10_000 in
  (* [fn] runs in any case, and its request is one of the two when there was room for it. *)
  let request name expected fn =
    Load.during_request load (fun room ->
      let said =
        match room with
        | Ok () -> "yes"
        | Error why -> Fmt.to_to_string Load.pp_full why
      in
      Alcotest.(check string) name expected said;
      fn ())
  in
  let no_more = "more than 2 requests at the same time" in
  let too_much = "responses of 10000 bytes or more wait for their clients" in
  request "the first one" "yes" (fun () ->
    request "the second one" "yes" (fun () ->
      request "one more" no_more (fun () ->
        check_load "it does not count" load ~requests:2;
        request "and one more" no_more ignore));
    request "one of the two is over" "yes" ignore);
  Alcotest.check_raises "its own exception" Exit (fun () ->
    request "one that fails" "yes" (fun () -> raise Exit));
  Alcotest.check_raises "its own exception" Exit (fun () ->
    while_others_wait load 10_000 (fun () ->
      request "one that fails, without room" too_much (fun () -> raise Exit)));
  check_load "all are over, however they ended" load;
  while_others_wait load 9_999 (fun () ->
    request "almost as much waits as may" "yes" ignore)

(* The same numbers for bytes, and for responses. *)
let pressure () =
  let expected =
    [ (0, 0.); (250, 0.); (300, 0.2); (375, 0.5); (450, 0.8); (500, 1.); (1000, 1.); (3000, 1.) ]
  in
  let check name pressure_of =
    Alcotest.(check (list (pair int (float 1e-9)))) name expected
      (List.map (fun (used, _) -> (used, pressure_of used)) expected)
  in
  let unit = 100 in
  check "so many of 1000 parts of the bytes" (fun parts ->
    let load = Load.create ~requests:1 ~unsent:(1000 * unit) in
    while_others_wait load (parts * unit) (fun () -> Load.pressure load));
  check "so many of 1000 responses" (fun responses ->
    let load = Load.create ~requests:1000 ~unsent:1 in
    let rec during n =
      if n = 0 then Load.pressure load
      else Load.while_sent load [ "" ] (fun () -> during (n - 1))
    in
    during responses);
  let load = Load.create ~requests:1000 ~unsent:(1000 * unit) in
  Alcotest.(check (float 1e-9)) "the higher one counts" 0.5
    (Load.while_sent load [ "" ] (fun () ->
       while_others_wait load (375 * unit) (fun () -> Load.pressure load)))

(* -- Texts that wait --------------------------------------------------------- *)

(* Some of them are equal, but no two are the same. *)
let texts =
  Array.map
    (fun length -> String.make length 'x')
    [| 10; Unsent.least - 1; Unsent.least; Unsent.least; 5000; 5000; 100_000 |]

type step =
  | Begin of int list  (* somebody sends these *)
  | End of int

let show_step = function
  | Begin these -> Fmt.str "begin %s" (String.concat "+" (List.map string_of_int these))
  | End i -> Fmt.str "end %d" i

let each_counts_once =
  let open QCheck2.Gen in
  let some_texts = list_size (int_range 0 4) (int_range 0 (Array.length texts - 1)) in
  let step =
    oneof [ map (fun these -> Begin these) some_texts; map (fun i -> End i) (int_range 0 100) ]
  in
  QCheck2.Test.make ~name:"each text counts once" ~count:300
    ~print:(QCheck2.Print.list show_step)
    (list_size (int_range 1 30) step)
    (fun steps ->
      let load = C.any_load () in
      Eio_mock.Backend.run @@ fun () ->
      Eio.Switch.run @@ fun sw ->
      let sending = ref [] in
      let run = function
        | Begin these ->
          let taken, set_taken = Eio.Promise.create () in
          Eio.Fiber.fork ~sw (fun () ->
            Load.while_kept load (List.map (Array.get texts) these) (fun () ->
              Eio.Promise.await taken));
          sending := (these, set_taken) :: !sending
        | End i -> (
            match !sending with
            | [] -> ()
            | all ->
              let one = List.nth all (i mod List.length all) in
              Eio.Promise.resolve (snd one) ();
              Eio.Fiber.yield ();
              sending := List.filter (fun other -> other != one) all)
      in
      let check () =
        let bytes i =
          let length = String.length texts.(i) in
          if length < Unsent.least then 0 else length
        in
        let expected =
          List.concat_map fst !sending
          |> List.sort_uniq Int.compare
          |> List.fold_left (fun sum i -> sum + bytes i) 0
        in
        if Load.unsent load <> expected then
          QCheck2.Test.fail_reportf "%d bytes, not %d" (Load.unsent load) expected
      in
      List.iter (fun step -> run step; check ()) steps;
      List.iter (fun _ -> run (End 0); check ()) steps;
      Load.unsent load = 0)

(* Texts of the same length that differ in the middle or not, and texts that are equal: what
   counts is only whether they are the same one. *)
let texts_that_look_alike () =
  let load = C.any_load () in
  let with_x_at place = String.init 10_000 (fun i -> if i = place then 'x' else '-') in
  let alike = [ with_x_at 0; with_x_at 0; with_x_at 5_000; with_x_at 5_001; with_x_at 9_999 ] in
  Load.while_kept load alike (fun () ->
    check_load "five texts" load ~unsent:50_000;
    Load.while_kept load (List.tl alike) (fun () -> check_load "four again" load ~unsent:50_000);
    check_load "they still wait" load ~unsent:50_000);
  check_load "none waits" load

let rec wait_until condition =
  if not (condition ()) then begin
    Unix.sleepf 0.001;
    wait_until condition
  end

(* The file that everybody wants is in the memory once, whichever domain sends it. *)
let one_text_in_several_domains () =
  let text = String.make 100_000 'x' in
  let load = Load.create ~requests:1 ~unsent:(2 * String.length text) in
  let sending = Atomic.make 0 and is_taken = Atomic.make false in
  let send () =
    Load.while_kept load [ text ] (fun () ->
      Atomic.incr sending;
      wait_until (fun () -> Atomic.get is_taken))
  in
  let domains = List.init 3 (fun _ -> Domain.spawn send) in
  wait_until (fun () -> Atomic.get sending = 3);
  check_load "three domains send it" load ~unsent:(String.length text);
  Atomic.set is_taken true;
  List.iter Domain.join domains;
  check_load "nobody does" load

(* Whatever they do at the same time, in the end nothing is left, and there were never more
   requests than there may be. *)
let domains_that_hurry () =
  let most = 2 in
  let load = Load.create ~requests:most ~unsent:max_int in
  let running = Atomic.make 0 and too_many = Atomic.make 0 in
  let request = function
    | Error _ -> ()
    | Ok () ->
      if Atomic.fetch_and_add running 1 >= most then Atomic.incr too_many;
      Atomic.decr running
  in
  let hurry domain () =
    for i = 0 to 20_000 do
      let some = [ texts.(i mod 7); texts.((i + domain) mod 5) ] in
      Load.while_sent load some (fun () -> Load.during_request load request)
    done
  in
  List.iter Domain.join (List.init 3 (fun domain -> Domain.spawn (hurry domain)));
  Alcotest.(check int) "too many requests" 0 (Atomic.get too_many);
  check_load "nothing is left" load;
  Alcotest.(check int) "nobody waits" 0 (Load.waiting load)

(* They ask for nothing but places, so that they meet at the counter and not at a lock. *)
let the_last_place () =
  let domains = 3 and times = 100_000 in
  let in_each fn = List.iter Domain.join (List.init domains (fun _ -> Domain.spawn fn)) in
  let ask_often ~requests fn =
    let load = Load.create ~requests ~unsent:1 in
    in_each (fun () -> for _ = 1 to times do Load.during_request load fn done);
    check_load "all are over" load
  in
  let refused = Atomic.make 0 in
  ask_often ~requests:domains (function
    | Ok () -> ()
    | Error _ -> Atomic.incr refused);
  Alcotest.(check int) "refused with a place for each of them" 0 (Atomic.get refused);
  let inside = Atomic.make 0 and too_many = Atomic.make 0 in
  ask_often ~requests:1 (function
    | Ok () ->
      if Atomic.fetch_and_add inside 1 > 0 then Atomic.incr too_many;
      Atomic.decr inside
    | Error _ -> ());
  Alcotest.(check int) "two with the only place" 0 (Atomic.get too_many)

(* A page that is in the memory once does not get larger with those who want it. *)
let a_page_for_many () =
  let length = 100_000 in
  let page = String.make length 'x' in
  let respond ~sw:_ ~sleep:_ (r : Application.request) =
    C.text (if r.target.path = "/page" then page else String.make length 'x')
  in
  let load = C.any_load () in
  C.with_clients ~load respond @@ fun connect ->
  let ask path =
    let c = connect () in
    C.take_only c 0;
    C.send c (C.request path);
    c
  in
  let many = List.init 10 (fun _ -> ask "/page") in
  let first = List.hd many in
  first.sleep 1.;
  check_load "ten want one page" load ~requests:10 ~unsent:length;
  let others = List.init 3 (fun _ -> ask "/") in
  first.sleep 1.;
  check_load "three get a page of their own" load ~requests:13 ~unsent:(4 * length);
  C.take first max_int;
  first.sleep 1.;
  check_load "nine still wait" load ~requests:12 ~unsent:(4 * length);
  List.iter (fun c -> C.take c max_int) many;
  first.sleep 1.;
  check_load "none of them waits" load ~requests:3 ~unsent:(3 * length);
  List.iter C.leave others;
  first.sleep 1.;
  check_load "and the others have left" load

let streams_of_one_client () =
  let page = String.make 10_000 'x' in
  let load = C.any_load () in
  H.with_client ~load ~settings:zero_window (fun ~sleep:_ _ -> C.text page) @@ fun t ->
  List.iter (fun id -> H.request t id "/") [ 1; 3; 5 ];
  H.check "the heads" t [ "1: 200"; "3: 200"; "5: 200" ];
  check_load "three want one page" load ~requests:3 ~unsent:10_000;
  H.window t 3 10_000;
  H.check "one gets it" t [ "3: 10000 bytes, the end" ];
  check_load "two still wait" load ~requests:2 ~unsent:10_000;
  List.iter (H.reset t) [ 1; 5 ];
  H.check "and do not want it any more" t [];
  check_load "nobody waits" load

(* The handler is done, but the server wants to know first whether the rest of the request
   comes. *)
let a_response_before_the_end_of_the_request () =
  let page = String.make 10_000 'x' in
  let load = C.any_load () in
  C.with_client ~load (fun ~sleep:_ _ -> C.text page) @@ fun c ->
  C.send c (Test_connection.announce 5);
  c.sleep 1.;
  Alcotest.(check string) "nothing was sent" "" (C.received c);
  check_load "the response waits" load ~requests:1 ~unsent:10_000;
  C.send c "hello";
  c.sleep 0.5;
  Test_connection.check_answers "it was sent" [ (200, page) ] c;
  check_load "nothing waits" load

(* -- Clients that take nothing ------------------------------------------------ *)

(* As many bytes may wait. *)
let room = 1000 * 1024
let with_room () = Load.create ~requests:100 ~unsent:room

(* The client gets a text of [size] bytes and takes nothing of it, while [elsewhere] bytes
   wait for others. It has [seconds]. *)
let time_to_take_something () =
  let check name ?(limits = Limits.default) ?(elsewhere = 0) ~size seconds =
    let respond ~sleep:_ _ = C.text (String.make size 'x') in
    let load = with_room () in
    C.with_client ~limits ~load respond (fun c ->
      while_others_wait load elsewhere (fun () ->
        C.take_only c 0;
        C.send c (C.request "/");
        Test_connection.check_time name seconds (C.await_closed c);
        Test_connection.check_endings name [ "GET / 200 stalled" ] c));
    let load = with_room () in
    H.with_client ~limits ~load ~settings:zero_window respond (fun t ->
      while_others_wait load elsewhere (fun () ->
        H.request t 1 "/";
        H.check (name ^ ", HTTP/2: the head") t [ "1: 200" ];
        t.c.sleep (seconds -. 0.1);
        H.check (name ^ ", HTTP/2: there is still time") t [];
        t.c.sleep 1.1;
        H.check (name ^ ", HTTP/2: not any more") t [ "1: reset CANCEL" ]))
  in
  let { Limits.write; close; _ } = Limits.default in
  check "a quarter of the room" ~size:(room / 4) write;
  check "three eighths" ~size:(room * 3 / 8) ((write +. close) /. 2.);
  check "a half" ~size:(room / 2) close;
  check "all of it" ~size:room close;
  check "more than there is" ~size:(2 * room) close;
  check "a small text, and others wait for much" ~elsewhere:(room / 2) ~size:10 close;
  check "a limit that is shorter anyway" ~limits:{ Limits.default with write = 1. } ~size:room 1.

(* The time does not go down at once, so nobody has to go who need not. *)
let who_has_waited_the_longest () =
  let load = with_room () in
  let respond ~sw:_ ~sleep:_ _ = C.text (String.make (room / 6) 'x') in
  C.with_clients ~load respond @@ fun connect ->
  let ask () =
    let c = connect () in
    C.take_only c 0;
    C.send c (C.request "/");
    c
  in
  let first = ask () in
  first.sleep 25.;
  let second = ask () in
  first.sleep 15.;
  check_load "two wait" load ~requests:2 ~unsent:(2 * (room / 6));
  let third = ask () in
  Test_connection.check_time "the first one has to go when there are three" 40.
    (C.await_closed first);
  (* Two have a third of the room, and that is a third of the way from a quarter to a half. *)
  let { Limits.write; close; _ } = Limits.default in
  let time_with_two = write -. ((write -. close) /. 3.) in
  Test_connection.check_time "the second one has more time then" (25. +. time_with_two)
    (C.await_closed second);
  C.take third max_int;
  third.sleep 0.5;
  Test_connection.check_answers "and the third one gets its response"
    [ (200, String.make (room / 6) 'x') ] third

(* Who says that there is no limit means it. *)
let no_limit () =
  let limits = { Limits.default with write = infinity } in
  let respond ~sleep:_ _ = C.text (String.make room 'x') in
  C.with_client ~limits ~load:(with_room ()) respond @@ fun c ->
  C.take_only c 0;
  C.send c (C.request ~headers:C.close "/");
  c.sleep 10_000.;
  Alcotest.(check bool) "the server waits" false (C.is_closed c);
  C.take c max_int;
  ignore (C.await_closed c : float);
  Test_connection.check_endings "no limit" [ "GET / 200 whole" ] c

(* There is no more room at all, and this client reads. *)
let a_client_that_reads () =
  let slice = Output.slice_size in
  let slices = room / slice in
  let page = String.make (slices * slice) 'x' in
  let respond ~sleep:_ _ = C.text page in
  let load () = Load.create ~requests:100 ~unsent:(slices * slice) in
  C.with_client ~load:(load ()) respond (fun c ->
    C.take_only c 0;
    C.send c (C.request ~headers:C.close "/");
    while not (C.is_closed c) do
      c.sleep 1.;
      C.take c slice
    done;
    Test_connection.check_answers "a slice in a second" [ (200, page) ] c;
    Test_connection.check_endings "a slice in a second" [ "GET / 200 whole" ] c);
  H.with_client ~load:(load ()) ~settings:zero_window respond (fun t ->
    H.request t 1 "/";
    for _ = 1 to slices do
      t.c.sleep 1.;
      H.window t 0 slice;
      H.window t 1 slice
    done;
    Test_outbox.settle ();
    H.check_endings t [ "GET / 200 whole" ])

(* Others have as much time as always, however much waits. *)
let the_other_limits () =
  let respond ~sleep (r : Application.request) =
    if r.head.meth = `POST then C.text (Body.to_string r.body)
    else begin
      sleep 100.;
      C.text "late"
    end
  in
  let while_much_waits wire fn =
    let load = with_room () in
    C.with_client ~load respond @@ fun c ->
    while_others_wait load (room / 2) (fun () ->
      C.send c wire;
      fn c)
  in
  let check name wire status seconds =
    while_much_waits wire (fun c ->
      ignore (C.await_closed c : float);
      Alcotest.(check (list int)) name [ status ] (List.map fst (Test_connection.answers c));
      Test_connection.check_time name seconds (fst (List.hd (List.rev c.writes))))
  in
  let { Limits.idle; head; body; handler; _ } = Limits.default in
  while_much_waits "" (fun c ->
    Test_connection.check_time "until the first request" idle (C.await_closed c));
  check "a head" "GET / HT" 408 head;
  check "a body" (Test_connection.announce ~headers:C.close 5) 408 body;
  check "a handler" (C.request ~headers:C.close "/") 504 handler

(* -- Requests that the server does not take on -------------------------------- *)

let too_much_waits () =
  let length = 100_000 and calls = ref 0 in
  let respond ~sw:_ ~sleep:_ (r : Application.request) =
    incr calls;
    C.text (if r.target.path = "/long" then String.make length 'x' else "ok")
  in
  let load = Load.create ~requests:100 ~unsent:length in
  C.with_clients ~load respond @@ fun connect ->
  let greedy = connect () in
  let other = connect () in
  C.take_only greedy 0;
  C.send greedy (C.request "/long");
  other.sleep 1.;
  C.send other (C.request "/");
  other.sleep 0.5;
  let refused = (503, "responses of 100000 bytes or more wait for their clients") in
  Test_connection.check_answers "there is no room" [ refused ] other;
  Alcotest.(check int) "no handler was called for it" 1 !calls;
  Test_connection.check_time "who takes nothing has to go" Limits.default.close
    (C.await_closed greedy);
  C.send other (C.request "/");
  other.sleep 0.5;
  Test_connection.check_answers "now there is room" [ refused; (200, "ok") ] other

let too_many_requests () =
  let load = Load.create ~requests:2 ~unsent:max_int in
  C.with_clients ~limits:H.patient ~load ~on_failure:H.sorry ~secure:H.agreed (fun ~sw:_ -> H.waits)
  @@ fun connect ->
  let first = H.begun ~limits:H.patient (connect ()) in
  let second = H.begun ~limits:H.patient (connect ()) in
  H.request first 1 "/10";
  H.request first 3 "/20";
  H.check "two requests" first [];
  H.request second 1 "/0";
  H.check "one more, of somebody else" second [ "1: 503"; {|1: data "sorry", the end|} ];
  first.c.sleep 11.;
  H.check "one of the two is over" first (H.answered 1 "/10");
  H.request second 3 "/0";
  H.check "now there is room" second (H.answered 3 "/0")

(* The rest of a request that was refused is read, so that the connection can go on. *)
let a_refused_request_with_a_body () =
  let load = Load.create ~requests:1 ~unsent:max_int in
  C.with_clients ~load ~limits:H.patient ~on_failure:H.sorry (fun ~sw:_ -> H.waits)
  @@ fun connect ->
  let slow = connect () in
  let other = connect () in
  C.send slow (C.request "/3");
  slow.sleep 1.;
  C.send other (Test_connection.announce 5);
  slow.sleep 1.;
  check_load "only who was taken on counts" load ~requests:1;
  C.send other "hello";
  slow.sleep 2.;
  Test_connection.check_answers "there was no room" [ (503, "sorry") ] other;
  C.send other (C.request "/0");
  slow.sleep 0.5;
  Test_connection.check_answers "now there is" [ (503, "sorry"); (200, "/0") ] other

(* Small responses that nobody takes, and that keep the places of others. *)
let small_responses () =
  let load = Load.create ~requests:8 ~unsent:max_int in
  C.with_clients ~load ~secure:H.agreed (fun ~sw:_ -> H.ok) @@ fun connect ->
  let greedy = H.begun ~settings:zero_window (connect ()) in
  List.iter (fun id -> H.request greedy id "/") [ 1; 3 ];
  H.check "two of eight wait" greedy [ "1: 200"; "3: 200" ];
  greedy.c.sleep 30.;
  H.check "they have much time" greedy [];
  List.iter (fun id -> H.request greedy id "/") [ 5; 7 ];
  H.check "four of eight wait" greedy [ "5: 200"; "7: 200" ];
  greedy.c.sleep 1.5;
  H.check "that is too many, and the first ones go first" greedy
    [ "1: reset CANCEL"; "3: reset CANCEL" ];
  greedy.c.sleep 30.;
  H.check "now there is time again" greedy []

(* Who is refused, and does not even take that, keeps nobody else away. *)
let refused_requests_that_wait () =
  let load = Load.create ~requests:3 ~unsent:max_int in
  C.with_clients ~load ~limits:H.patient ~on_failure:H.sorry ~secure:H.agreed (fun ~sw:_ -> H.waits)
  @@ fun connect ->
  let slow = H.begun ~limits:H.patient (connect ()) in
  let greedy = H.begun ~limits:H.patient ~settings:zero_window (connect ()) in
  List.iter (fun id -> H.request slow id "/1") [ 1; 3; 5 ];
  Test_outbox.settle ();
  List.iter (fun id -> H.request greedy id "/0") [ 1; 3 ];
  H.check "there is no room" greedy [ "1: 503"; "3: 503" ];
  check_load "only who was taken on counts" load ~requests:3;
  Alcotest.(check int) "but both responses wait" 2 (Load.waiting load);
  slow.c.sleep 1.1;
  H.check "the others are done" slow
    [ "1: 200"; "3: 200"; "5: 200"; {|1: data "/1", the end|}; {|3: data "/1", the end|};
      {|5: data "/1", the end|} ];
  H.request slow 7 "/0";
  H.check "there is room, though the refused ones still wait" slow (H.answered 7 "/0")

(* Even a 503 needs memory. When as many responses wait as there may be requests, a client
   with HTTP/2 only hears that nothing was done for the next one. *)
let too_many_responses () =
  let load = Load.create ~requests:2 ~unsent:max_int in
  C.with_clients ~load ~on_failure:H.sorry ~secure:H.agreed (fun ~sw:_ -> H.ok) @@ fun connect ->
  let greedy = H.begun ~settings:zero_window (connect ()) in
  let other = H.begun (connect ()) in
  List.iter (fun id -> H.request greedy id "/") [ 1; 3 ];
  H.check "two responses" greedy [ "1: 200"; "3: 200" ];
  H.request other 1 "/";
  H.check "not one more" other [ "1: reset REFUSED_STREAM" ];
  greedy.c.sleep 3.;
  H.check "who takes nothing has to go" greedy [ "1: reset CANCEL"; "3: reset CANCEL" ];
  H.request other 3 "/";
  H.check "now there is room" other (H.answered 3 "ok")

(* -- Streams that take their data from somewhere ------------------------------- *)

(* Bodies of [blocks] blocks, each as large as those of a file. [held] is how many there are
   in the memory. *)
let from_a_file ~held ~blocks : Response.t =
  let block = Output.slice_size in
  let write { Response.send; await_turn; _ } =
    for _ = 1 to blocks do
      await_turn ();
      incr held;
      Fun.protect ~finally:(fun () -> decr held) (fun () -> send (String.make block 'x'))
    done
  in
  let body = Response.Stream { length = Some (blocks * block); write } in
  { status = `OK; headers = Http.Header.init (); body }

(* A browser that wants a hundred pictures. *)
let many_files_on_one_connection () =
  let held = ref 0 and load = C.any_load () and count = 100 in
  let respond ~sleep:_ _ = from_a_file ~held ~blocks:2 in
  let settings = [ Frame.Initial_window_size Frame.max_number ] in
  H.with_client ~load ~limits:H.patient ~settings respond @@ fun t ->
  H.window t 0 (Frame.max_number - Frame.default_window);
  C.take_only t.c 0;
  for i = 0 to count - 1 do H.request t ((2 * i) + 1) "/" done;
  let most = ref 0 in
  let look () =
    Test_outbox.settle ();
    most := max !most !held;
    Alcotest.(check int) "what is in the memory counts" (!held * Output.slice_size)
      (Load.unsent load)
  in
  look ();
  Alcotest.(check int) "all of them have begun" count (Load.waiting load);
  while Load.requests load > 0 do
    C.take t.c Output.slice_size;
    look ()
  done;
  (* A few have their turn, and the last blocks of a few others are being written. *)
  if !most > 2 * Kirin_http.Outbox.most_turns then
    Alcotest.failf "%d blocks were in the memory at the same time" !most

(* A client may want to see the head before it opens the window. *)
let the_head_before_a_turn () =
  let respond ~sleep:_ (r : Application.request) : Response.t =
    let write { Response.send; await_turn; _ } =
      await_turn ();
      if r.target.path = "/broken" then failwith "the file is broken";
      send "abc"
    in
    { status = `OK; headers = Http.Header.init (); body = Stream { length = None; write } }
  in
  H.with_client ~settings:zero_window respond (fun t ->
    H.request t 1 "/";
    H.check "the head" t [ "1: 200" ];
    H.window t 1 10;
    H.check "the rest" t [ {|1: data "abc"|}; {|1: data "", the end|} ]);
  H.with_client respond (fun t ->
    H.request t 1 "/broken";
    H.check "who need not wait can still fail" t [ "1: 500"; {|1: data "sorry", the end|} ]);
  C.with_client respond (fun c ->
    C.send c (C.request ~headers:C.close "/");
    ignore (C.await_closed c : float);
    Test_connection.check_answers "with HTTP/1.1 it is always its turn" [ (200, "abc") ] c)

let tests =
  [
    Alcotest.test_case "limits that make no sense" `Quick limits_that_make_no_sense;
    Alcotest.test_case "room for requests" `Quick room_for_requests;
    Alcotest.test_case "pressure" `Quick pressure;
    QCheck_alcotest.to_alcotest each_counts_once;
    Alcotest.test_case "texts that look alike" `Quick texts_that_look_alike;
    Alcotest.test_case "one text in several domains" `Quick one_text_in_several_domains;
    Alcotest.test_case "domains that hurry" `Quick domains_that_hurry;
    Alcotest.test_case "the last place" `Quick the_last_place;
    Alcotest.test_case "a page for many" `Quick a_page_for_many;
    Alcotest.test_case "streams of one client" `Quick streams_of_one_client;
    Alcotest.test_case "a response before the end of the request" `Quick
      a_response_before_the_end_of_the_request;
    Alcotest.test_case "time to take something" `Quick time_to_take_something;
    Alcotest.test_case "who has waited the longest" `Quick who_has_waited_the_longest;
    Alcotest.test_case "small responses" `Quick small_responses;
    Alcotest.test_case "no limit" `Quick no_limit;
    Alcotest.test_case "a client that reads" `Quick a_client_that_reads;
    Alcotest.test_case "the other limits" `Quick the_other_limits;
    Alcotest.test_case "too much waits" `Quick too_much_waits;
    Alcotest.test_case "too many requests" `Quick too_many_requests;
    Alcotest.test_case "a refused request with a body" `Quick a_refused_request_with_a_body;
    Alcotest.test_case "refused requests that wait" `Quick refused_requests_that_wait;
    Alcotest.test_case "too many responses" `Quick too_many_responses;
    Alcotest.test_case "many files on one connection" `Quick many_files_on_one_connection;
    Alcotest.test_case "the head before a turn" `Quick the_head_before_a_turn;
  ]
