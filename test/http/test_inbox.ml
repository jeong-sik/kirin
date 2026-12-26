module Body = Kirin_http.Body
module Frame = Kirin_http.Frame
module Inbox = Kirin_http.Inbox

let check_allowed = Test_frame.check_allowed
let window = 100_000

(* [fn] gets an inbox, and a function that checks what the client was given since the last
   time. *)
let with_inbox ?length fn =
  Eio_mock.Backend.run @@ fun () ->
  let given = ref [] in
  let check_given name expected =
    let news = List.rev !given in
    given := [];
    Alcotest.(check (list int)) name expected news
  in
  fn (Inbox.create ~length ~window ~give:(fun n -> given := n :: !given)) check_given

let body ?(limit = 1_000_000) inbox =
  Inbox.body inbox ~limit ~ensure:(fun () -> Inbox.await inbox)

let read body =
  match Body.to_result body with
  | Ok s -> s
  | Error e -> Fmt.str "%a" Body.pp_error e

let cut_short = Fmt.str "%a" Body.pp_error Body.Cut_short

let add ?expected ?(padding = 0) name inbox data =
  check_allowed ?expected name
    (Inbox.add inbox ~size:(String.length data + padding) (Cstruct.of_string data))

let xs length = String.make length 'x'

let put_together () =
  with_inbox @@ fun inbox check_given ->
  add "a frame" inbox "abc";
  add "an empty one" inbox "";
  add "another one" inbox "def";
  Alcotest.(check bool) "more may come" false (Inbox.is_finished inbox);
  check_allowed "the end" (Inbox.finish inbox);
  Alcotest.(check bool) "nothing more comes" true (Inbox.is_finished inbox);
  Alcotest.(check int) "received" 6 (Inbox.received inbox);
  Alcotest.(check string) "read" "abcdef" (read (body inbox));
  check_given "no window for a request that has ended" []

let read_as_it_arrives () =
  with_inbox @@ fun inbox _ ->
  let waits = ref 0 in
  let ensure () = incr waits; Inbox.await inbox in
  let source = Body.source (Inbox.body inbox ~ensure ~limit:100) in
  let pieces = ref [] in
  let rec read () =
    let buffer = Cstruct.create 2 in
    match Eio.Flow.single_read source buffer with
    | n ->
      pieces := Cstruct.to_string ~len:n buffer :: !pieces;
      read ()
    | exception End_of_file -> ()
  in
  Eio.Fiber.both read (fun () ->
    List.iter (fun data -> add "a frame" inbox data; Wire.settle ()) [ "abc"; "d"; "ef" ];
    check_allowed "the end" (Inbox.finish inbox));
  Alcotest.(check (list string)) "pieces" [ "ab"; "c"; "d"; "ef" ] (List.rev !pieces);
  Alcotest.(check int) "it waits only when there is nothing" 4 !waits

let nobody_reads () =
  with_inbox @@ fun inbox check_given ->
  add "all that the window lets" inbox (xs Frame.default_window);
  add "one more" inbox "x" ~expected:"stream: FLOW_CONTROL_ERROR";
  check_given "nothing" []

let somebody_reads () =
  with_inbox @@ fun inbox check_given ->
  let source = Body.source (body inbox) in
  let take n = Eio.Flow.read_exact source (Cstruct.create n) in
  add "all that the window lets" inbox (xs Frame.default_window);
  take 1;
  check_given "a larger window" [ window - Frame.default_window ];
  take 49_998;
  check_given "nothing for less than a half of it" [];
  take 1;
  check_given "a half" [ 50_000 ];
  add "all that the window lets now" inbox (xs (window - Frame.default_window + 50_000));
  add "one more" inbox "x" ~expected:"stream: FLOW_CONTROL_ERROR"

let read_after_its_end () =
  with_inbox @@ fun inbox check_given ->
  add "all that the window lets" inbox (xs Frame.default_window);
  check_allowed "the end" (Inbox.finish inbox);
  Alcotest.(check int) "read" Frame.default_window (String.length (read (body inbox)));
  check_given "nobody needs a window any more" []

let no_larger_window_than_needed () =
  let begin_to_read ~length expected =
    with_inbox ~length @@ fun inbox check_given ->
    add "the first byte" inbox "x";
    ignore (Eio.Flow.single_read (Body.source (body inbox)) (Cstruct.create 1));
    check_given (Fmt.str "%d bytes" length) expected
  in
  begin_to_read ~length:Frame.default_window [];
  begin_to_read ~length:(Frame.default_window + 1) [ window - Frame.default_window ]

let padding () =
  with_inbox @@ fun inbox check_given ->
  add "padding" inbox "" ~padding:32_766;
  check_given "less than a half of the window" [];
  add "one more" inbox "" ~padding:1;
  check_given "a half" [ 32_767 ];
  add "with data" inbox (xs 65_000) ~padding:535;
  add "nothing is left" inbox "" ~padding:1 ~expected:"stream: FLOW_CONTROL_ERROR";
  Alcotest.(check int) "it is not a part of the body" 65_000 (Inbox.received inbox)

let announced () =
  with_inbox ~length:5 (fun inbox _ ->
    add "a part" inbox "abc";
    check_allowed "the end" (Inbox.finish inbox) ~expected:"stream: PROTOCOL_ERROR");
  with_inbox ~length:5 (fun inbox _ ->
    add "too much" inbox "abcdef" ~expected:"stream: PROTOCOL_ERROR");
  with_inbox ~length:5 (fun inbox _ ->
    add "all of it" inbox "abcde";
    Alcotest.(check string) "does not wait for the end of the stream" "abcde"
      (read (body inbox));
    check_allowed "which may come later" (Inbox.finish inbox));
  with_inbox ~length:0 (fun inbox _ ->
    Alcotest.(check string) "nothing" "" (read (body inbox)))

let limits () =
  let too_long = Fmt.str "%a" Body.pp_error (Body.Too_large { limit = 10 }) in
  with_inbox ~length:11 (fun inbox _ ->
    Alcotest.(check string) "refused before it arrives" too_long
      (read (body inbox ~limit:10)));
  with_inbox (fun inbox _ ->
    add "the limit" inbox "0123456789";
    check_allowed "the end" (Inbox.finish inbox);
    Alcotest.(check string) "is not too much" "0123456789" (read (body inbox ~limit:10)));
  with_inbox (fun inbox _ ->
    add "more than the limit" inbox "0123456789x";
    Alcotest.(check string) "refused" too_long (read (body inbox ~limit:10)))

let cut () =
  with_inbox (fun inbox _ ->
    add "a part" inbox "abc";
    Inbox.cut inbox;
    let source = Body.source (body inbox) in
    let buffer = Cstruct.create 10 in
    Alcotest.(check int) "what has arrived" 3 (Eio.Flow.single_read source buffer);
    Alcotest.check_raises "is not all" (Body.Failed Cut_short) (fun () ->
      ignore (Eio.Flow.single_read source buffer)));
  with_inbox ~length:3 (fun inbox _ ->
    add "all of it" inbox "abc";
    Inbox.cut inbox;
    Alcotest.(check string) "nothing is missing" "abc" (read (body inbox)));
  with_inbox (fun inbox _ ->
    Eio.Fiber.both
      (fun () -> Alcotest.(check string) "while somebody waits" cut_short (read (body inbox)))
      (fun () -> Wire.settle (); Inbox.cut inbox));
  with_inbox (fun inbox check_given ->
    Inbox.cut inbox;
    Alcotest.(check string) "before anybody reads" cut_short (read (body inbox));
    check_given "no window for a stream that has ended" [])

(* A client that sends as much as it may, whatever its frames are like, and a handler that
   reads as it likes. One of them would wait for ever if a byte of the window got lost. *)
let any_frames =
  let open QCheck2.Gen in
  let frame =
    pair (oneof [ int_range 0 3; int_range 0 16_000 ]) (oneof [ pure 0; int_range 0 255 ])
  in
  let sizes = oneof [ int_range 1 10; int_range 1 40_000 ] in
  QCheck2.Test.make ~name:"any frames, read in any pieces" ~count:300
    ~print:QCheck2.Print.(triple bool (list (pair int int)) (list int))
    (triple bool (list_size (int_range 0 60) frame) (list_size (int_range 1 5) sizes))
    (fun (announces, frames, sizes) ->
      Eio_mock.Backend.run @@ fun () ->
      let total = List.fold_left (fun sum (n, _) -> sum + n) 0 frames in
      let data = String.init total (fun i -> Char.chr (i * i / 7 land 0xff)) in
      let require condition what = if not condition then QCheck2.Test.fail_report what in
      let open_for = ref Frame.default_window and opened = Eio.Condition.create () in
      let give n =
        require (n >= Frame.default_window / 2) "a frame for a few bytes";
        open_for := !open_for + n;
        Eio.Condition.broadcast opened
      in
      let length = if announces then Some total else None in
      let inbox = Inbox.create ~length ~window ~give in
      let got = Buffer.create total in
      let send () =
        let sent = ref 0 in
        List.iter
          (fun (n, padding) ->
            while !open_for < n + padding do Eio.Condition.await_no_mutex opened done;
            open_for := !open_for - n - padding;
            add "a frame" inbox (String.sub data !sent n) ~padding;
            sent := !sent + n;
            require (!sent - Buffer.length got <= window) "more than the window is unread";
            if padding land 1 = 1 then Eio.Fiber.yield ())
          frames;
        check_allowed "the end" (Inbox.finish inbox)
      in
      let source = Body.source (body inbox) in
      let rec receive = function
        | [] -> receive sizes
        | size :: rest -> (
            let buffer = Cstruct.create size in
            match Eio.Flow.single_read source buffer with
            | n ->
              Buffer.add_string got (Cstruct.to_string ~len:n buffer);
              receive rest
            | exception End_of_file -> ())
      in
      Eio.Fiber.both send (fun () -> receive sizes);
      Buffer.contents got = data)

let tests =
  [
    Alcotest.test_case "put together" `Quick put_together;
    Alcotest.test_case "read as it arrives" `Quick read_as_it_arrives;
    Alcotest.test_case "nobody reads" `Quick nobody_reads;
    Alcotest.test_case "somebody reads" `Quick somebody_reads;
    Alcotest.test_case "read after its end" `Quick read_after_its_end;
    Alcotest.test_case "no larger window than needed" `Quick no_larger_window_than_needed;
    Alcotest.test_case "padding" `Quick padding;
    Alcotest.test_case "announced" `Quick announced;
    Alcotest.test_case "limits" `Quick limits;
    Alcotest.test_case "cut" `Quick cut;
    QCheck_alcotest.to_alcotest any_frames;
  ]
