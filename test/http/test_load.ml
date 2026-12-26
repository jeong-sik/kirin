(* What a server has taken on for all of its clients together, and what follows from that. *)

module C = Test_client
module H = Test_http2
module Application = Kirin_http.Application
module Body = Kirin_http.Body
module Frame = Kirin_http.Frame
module Limits = Kirin_http.Limits
module Load = Kirin_http.Load
module Output = Kirin_http.Output
module Unsent = Kirin_http.Unsent

let check_load name ?(requests = 0) ?(unsent = 0) load =
  Alcotest.(check (pair int int)) (name ^ ": requests, and bytes that wait") (requests, unsent)
    (Load.requests load, Load.unsent load)

(* -- The numbers ------------------------------------------------------------- *)

let limits_that_make_no_sense () =
  List.iter
    (fun (requests, unsent) ->
      match Load.create ~requests ~unsent with
      | (_ : Load.t) -> Alcotest.failf "%d requests and %d bytes" requests unsent
      | exception Invalid_argument _ -> ())
    [ (0, 1); (-1, 1); (1, 0); (1, -1) ]

let full () =
  let load = Load.create ~requests:2 ~unsent:1000 in
  let check name expected =
    let why = Option.map (Fmt.to_to_string Load.pp_full) (Load.full load) in
    Alcotest.(check (option string)) name expected why
  in
  let during fn = Load.during_request load fn in
  check "nothing to do" None;
  during (fun () ->
    during (fun () ->
      check "as many requests as there may be" None;
      during (fun () -> check "one more" (Some "more than 2 requests at the same time"));
      check "that one is over" None));
  Alcotest.check_raises "its own exception" Exit (fun () -> during (fun () -> raise Exit));
  check_load "all are over, however they ended" load;
  Load.add_unsent load 999;
  check "almost as much as may wait" None;
  Load.add_unsent load 1;
  check "as much" (Some "responses of 1000 bytes or more wait for their clients");
  Load.add_unsent load (-1);
  check "less again" None

let pressure () =
  let load = Load.create ~requests:1 ~unsent:1000 in
  let expected =
    [ (0, 0.); (250, 0.); (300, 0.2); (375, 0.5); (450, 0.8); (500, 1.); (1000, 1.); (3000, 1.) ]
  in
  let seen (unsent, _) =
    Load.add_unsent load (unsent - Load.unsent load);
    (unsent, Load.pressure load)
  in
  Alcotest.(check (list (pair int (float 1e-9)))) "for so many bytes" expected
    (List.map seen expected)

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
      let unsent = Unsent.create load in
      Eio_mock.Backend.run @@ fun () ->
      Eio.Switch.run @@ fun sw ->
      let sending = ref [] in
      let run = function
        | Begin these ->
          let taken, set_taken = Eio.Promise.create () in
          Eio.Fiber.fork ~sw (fun () ->
            Unsent.during unsent (List.map (Array.get texts) these) (fun () ->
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
  H.with_client ~load ~settings:[ Frame.Initial_window_size 0 ] (fun ~sleep:_ _ -> C.text page)
  @@ fun t ->
  List.iter (fun id -> H.request t id "/") [ 1; 3; 5 ];
  H.check "the heads" t [ "1: 200"; "3: 200"; "5: 200" ];
  check_load "three want one page" load ~requests:3 ~unsent:10_000;
  H.window t 3 10_000;
  H.check "one gets it" t [ "3: 10000 bytes, the end" ];
  check_load "two still wait" load ~requests:2 ~unsent:10_000;
  List.iter (H.reset t) [ 1; 5 ];
  H.check "and do not want it any more" t [];
  check_load "nobody waits" load

(* -- Clients that take nothing ------------------------------------------------ *)

(* As many bytes may wait. *)
let room = 1000 * 1024
let with_room () = Load.create ~requests:100 ~unsent:room

(* The client gets a text of [size] bytes and takes nothing of it, while [elsewhere] bytes
   wait for others. It has [seconds]. *)
let time_to_take_something () =
  let check name ?(limits = Limits.default) ?(elsewhere = 0) ~size seconds =
    let respond ~sleep:_ _ = C.text (String.make size 'x') in
    let while_others_wait load fn =
      Load.add_unsent load elsewhere;
      fn ();
      Load.add_unsent load (-elsewhere)
    in
    let load = with_room () in
    C.with_client ~limits ~load respond (fun c ->
      while_others_wait load (fun () ->
        C.take_only c 0;
        C.send c (C.request "/");
        Test_connection.check_time name seconds (C.await_closed c);
        Test_connection.check_endings name [ "GET / 200 stalled" ] c));
    let load = with_room () and settings = [ Frame.Initial_window_size 0 ] in
    H.with_client ~limits ~load ~settings respond (fun t ->
      while_others_wait load (fun () ->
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
  H.with_client ~load:(load ()) ~settings:[ Frame.Initial_window_size 0 ] respond (fun t ->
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
    Load.add_unsent load (room / 2);
    C.send c wire;
    fn c;
    Load.add_unsent load (-room / 2)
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

let tests =
  [
    Alcotest.test_case "limits that make no sense" `Quick limits_that_make_no_sense;
    Alcotest.test_case "full" `Quick full;
    Alcotest.test_case "pressure" `Quick pressure;
    QCheck_alcotest.to_alcotest each_counts_once;
    Alcotest.test_case "a page for many" `Quick a_page_for_many;
    Alcotest.test_case "streams of one client" `Quick streams_of_one_client;
    Alcotest.test_case "time to take something" `Quick time_to_take_something;
    Alcotest.test_case "no limit" `Quick no_limit;
    Alcotest.test_case "a client that reads" `Quick a_client_that_reads;
    Alcotest.test_case "the other limits" `Quick the_other_limits;
    Alcotest.test_case "too much waits" `Quick too_much_waits;
    Alcotest.test_case "too many requests" `Quick too_many_requests;
  ]
