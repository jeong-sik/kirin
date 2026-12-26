module Input = Kirin_http.Input

let contents r = Cstruct.to_string (Input.peek r)

let check_contents name expected r = Alcotest.(check string) name expected (contents r)

let scripted ?reads_in ?(initial_size = 16) ?(max_size = 64) () =
  let connection = Wire.scripted () in
  connection, Input.create ~initial_size ?reads_in ~max_size (Wire.source connection)

let event = Alcotest.of_pp (fun ppf -> function
  | `More -> Fmt.string ppf "More" | `End -> Fmt.string ppf "End" | `Full -> Fmt.string ppf "Full")

(* Runs [fn] with a switch for reads. The switch of a connection ends with the
   connection, and takes a read that still waits with it. *)
let with_switch fn =
  Eio_mock.Backend.run @@ fun () -> Eio.Switch.run fn

let ensure_and_consume () =
  Eio_mock.Backend.run @@ fun () ->
  let r = Wire.reader [ "ab"; "cd"; "ef" ] in
  Input.ensure r 3;
  check_contents "waits for enough, takes what comes" "abcd" r;
  Input.consume r 1;
  check_contents "the rest" "bcd" r;
  Input.ensure r 3;
  check_contents "enough was there" "bcd" r;
  Alcotest.check_raises "cannot consume more" (Invalid_argument "Input.consume: 4 of 3 bytes")
    (fun () -> Input.consume r 4);
  Alcotest.check_raises "the connection ends" End_of_file (fun () -> Input.ensure r 6);
  check_contents "what came before the end stays" "bcdef" r;
  Input.ensure r 5

let reset_is_an_end () =
  with_switch @@ fun sw ->
  let connection, r = scripted () in
  Wire.arrives connection "ab";
  Eio.Stream.add connection.events `Reset;
  Alcotest.check_raises "ensure" End_of_file (fun () -> Input.ensure r 3);
  check_contents "what came before stays" "ab" r;
  Alcotest.check event "read_ahead" `End (Input.read_ahead ~sw r);
  Alcotest.(check int) "nobody reads after the end" 2 connection.reads

let limited () =
  with_switch @@ fun sw ->
  let all = String.init 100 (fun i -> Char.chr (32 + i)) in
  let r = Input.create ~initial_size:8 ~max_size:64 (Eio.Flow.string_source all) in
  Alcotest.check_raises "more than it may hold" Input.Full (fun () -> Input.ensure r 65);
  Alcotest.(check int) "known without reading" 0 (Input.length r);
  Input.ensure r 64;
  check_contents "as much as it may hold" (String.sub all 0 64) r;
  Alcotest.check event "no room" `Full (Input.read_ahead ~sw r);
  Input.consume r 1;
  Alcotest.check event "room for one" `More (Input.read_ahead ~sw r);
  check_contents "one more" (String.sub all 1 64) r

(* The sizes of the space that reads get, when so many bytes arrive one after
   another and all of them are used at once. *)
let spaces arriving =
  let left = ref arriving and spaces = ref [] in
  let module Source = struct
    type t = unit

    let read_methods = []

    let single_read () dst =
      let n = List.hd !left in
      left := List.tl !left;
      spaces := Cstruct.length dst :: !spaces;
      min n (Cstruct.length dst)
  end in
  let source = Eio.Resource.T ((), Eio.Flow.Pi.source (module Source)) in
  let r = Input.create ~initial_size:8 ~max_size:50 source in
  List.iter
    (fun _ ->
      Input.ensure r 1;
      Input.consume r (Input.length r))
    arriving;
  List.rev !spaces

let follows_the_data () =
  Eio_mock.Backend.run @@ fun () ->
  let check name arriving expected =
    Alcotest.(check (list int)) name expected (spaces arriving)
  in
  check "little arrives" [ 3; 3; 3 ] [ 8; 8; 8 ];
  check "much arrives" [ 99; 99; 99; 99; 99 ] [ 8; 16; 32; 50; 50 ];
  check "little again" [ 99; 99; 99; 7; 7; 7 ] [ 8; 16; 32; 50; 8; 8 ];
  (* The first buffer would be full again, and the next one be made again. *)
  check "always as much as the first buffer holds" [ 8; 8; 8; 8 ] [ 8; 16; 16; 16 ]

let may_hold_more_later () =
  with_switch @@ fun sw ->
  let r = Input.create ~initial_size:8 ~max_size:16 (Eio.Flow.string_source (String.make 40 'x')) in
  Input.ensure r 16;
  Alcotest.check event "no room" `Full (Input.read_ahead ~sw r);
  Input.allow r 32;
  Input.ensure r 32;
  Alcotest.(check int) "as much as allowed" 32 (Input.length r);
  Input.allow r 8;
  Alcotest.(check int) "it does not go back" 32 (Input.max_size r)

(* The read that listens for the end of the connection while a handler runs is
   the first read of the next request. *)
let a_read_outlives_its_fiber () =
  with_switch @@ fun sw ->
  let connection, r = scripted () in
  Wire.arrives connection "ab";
  Input.ensure r 1;
  Wire.interrupt (fun () -> ignore (Input.read_ahead ~sw r));
  Wire.interrupt (fun () -> Input.ensure r 3);
  (* What came before the read began can be used while it waits. *)
  Input.consume r 2;
  Wire.arrives connection "cd";
  Input.ensure r 2;
  check_contents "nothing is lost" "cd" r;
  Alcotest.(check int) "one read got it" 2 connection.reads;
  Alcotest.(check int) "it was not cancelled" 0 connection.cancelled;
  Wire.interrupt (fun () -> ignore (Input.read_ahead ~sw r));
  Eio.Stream.add connection.events `End;
  Alcotest.check event "the end arrives in the same way" `End (Input.read_ahead ~sw r);
  Alcotest.(check int) "again one read" 3 connection.reads

(* One fiber listens for the end of the connection while another reads a body. *)
let waiting_together () =
  let check name ~first ~second =
    with_switch @@ fun sw ->
    let connection, r = scripted () in
    let done_ = ref [] in
    let fiber (who, wait) () =
      wait ~sw r;
      done_ := who :: !done_
    in
    Eio.Fiber.fork ~sw (fiber first);
    Eio.Fiber.fork ~sw (fiber second);
    Wire.settle ();
    Alcotest.(check int) (name ^ ": one read") 1 connection.reads;
    Wire.arrives connection "abc";
    Wire.settle ();
    Alcotest.(check (list string)) (name ^ ": both know") [ "body"; "watcher" ]
      (List.sort compare !done_);
    check_contents name "abc" r;
    Alcotest.(check int) (name ^ ": nobody reads on") 1 connection.reads
  in
  let watcher = ("watcher", fun ~sw r -> ignore (Input.read_ahead ~sw r)) in
  let body = ("body", fun ~sw:_ r -> Input.ensure r 2) in
  check "the watcher first" ~first:watcher ~second:body;
  check "the body first" ~first:body ~second:watcher

(* The read ran in a fiber that is cancelled. Whoever waited with it reads on. *)
let the_reading_fiber_is_cancelled () =
  with_switch @@ fun sw ->
  let connection, r = scripted () in
  let seen = ref None in
  Eio.Fiber.first
    (fun () -> Input.ensure r 1)
    (fun () ->
      Eio.Fiber.fork ~sw (fun () -> seen := Some (Input.read_ahead ~sw r));
      Wire.settle ());
  Wire.settle ();
  Alcotest.(check int) "the read was cancelled" 1 connection.cancelled;
  Alcotest.(check (option event)) "nothing has arrived" None !seen;
  Wire.arrives connection "ab";
  Wire.settle ();
  Alcotest.(check (option event)) "it goes on" (Some `More) !seen;
  check_contents "the bytes" "ab" r

let where_reads_run () =
  let cancelled_reads ~detached =
    let connection = Wire.scripted () in
    Eio_mock.Backend.run (fun () ->
      Eio.Switch.run @@ fun sw ->
      let reads_in = if detached then Some sw else None in
      let r = Input.create ?reads_in ~max_size:64 (Wire.source connection) in
      Wire.interrupt (fun () -> Input.ensure r 1);
      let cancelled = connection.cancelled in
      Wire.arrives connection "ab";
      Input.ensure r 1;
      check_contents "the bytes are there for the next one" "ab" r;
      cancelled)
  in
  Alcotest.(check int) "in the fiber that asks" 1 (cancelled_reads ~detached:false);
  Alcotest.(check int) "in the switch" 0 (cancelled_reads ~detached:true)

(* Whoever reads in whatever steps sees the bytes in their order. *)
type step = Ensure of int | Consume of int | Read_ahead | Interrupted_read_ahead

let pp_step ppf = function
  | Ensure n -> Fmt.pf ppf "ensure %d" n
  | Consume n -> Fmt.pf ppf "consume %d" n
  | Read_ahead -> Fmt.string ppf "read_ahead"
  | Interrupted_read_ahead -> Fmt.string ppf "interrupted read_ahead"

let any_steps =
  let max_size = 50 in
  let gen =
    QCheck2.Gen.(
      let step =
        oneof
          [
            map (fun n -> Ensure n) (int_range 0 (max_size + 5));
            map (fun n -> Consume n) (int_range 0 max_size);
            pure Read_ahead;
            pure Interrupted_read_ahead;
          ]
      in
      triple (string_size ~gen:printable (int_range 0 400))
        (list_size (int_range 0 40) (int_range 0 400))
        (list_size (int_range 0 60) step))
  in
  let print = QCheck2.Print.(triple string (list int) (list (Fmt.str "%a" pp_step))) in
  QCheck2.Test.make ~name:"any steps" ~count:2_000 ~print gen (fun (all, cuts, steps) ->
    with_switch @@ fun sw ->
    let r = Input.create ~initial_size:4 ~max_size (Wire.pieces (Wire.split cuts all)) in
    let consumed = ref 0 in
    let seen_is_right () =
      let seen = contents r in
      !consumed + String.length seen <= String.length all
      && seen = String.sub all !consumed (String.length seen)
    in
    let ahead = String.length all in
    List.for_all
      (fun step ->
        let had = Input.length r in
        (match step with
         | Ensure n -> (
             match Input.ensure r n with
             | () -> Input.length r >= n
             | exception Input.Full -> n > max_size
             | exception End_of_file -> !consumed + n > ahead)
         | Consume n ->
           let n = min n had in
           Input.consume r n;
           consumed := !consumed + n;
           Input.length r = had - n
         | Read_ahead -> (
             match Input.read_ahead ~sw r with
             | `More -> Input.length r > had
             | `Full -> had = max_size
             | `End -> !consumed + had = ahead)
         | Interrupted_read_ahead ->
           Eio.Fiber.first (fun () -> ignore (Input.read_ahead ~sw r)) (fun () -> ());
           Input.length r >= had)
        && Input.length r <= max_size
        && seen_is_right ())
      steps)

let tests =
  [
    Alcotest.test_case "ensure and consume" `Quick ensure_and_consume;
    Alcotest.test_case "a reset is an end" `Quick reset_is_an_end;
    Alcotest.test_case "limited" `Quick limited;
    Alcotest.test_case "follows the data" `Quick follows_the_data;
    Alcotest.test_case "may hold more later" `Quick may_hold_more_later;
    Alcotest.test_case "a read outlives its fiber" `Quick a_read_outlives_its_fiber;
    Alcotest.test_case "waiting together" `Quick waiting_together;
    Alcotest.test_case "the reading fiber is cancelled" `Quick the_reading_fiber_is_cancelled;
    Alcotest.test_case "where reads run" `Quick where_reads_run;
    QCheck_alcotest.to_alcotest any_steps;
  ]
