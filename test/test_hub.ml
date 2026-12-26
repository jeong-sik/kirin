module Hub = Kirin.Hub

let pp_news pp ppf : _ Hub.news -> unit = function
  | Message m -> Fmt.pf ppf "Message %a" pp m
  | Missed n -> Fmt.pf ppf "Missed %d" n
  | Closed -> Fmt.string ppf "Closed"

let news = Alcotest.testable (pp_news Fmt.int) ( = )
let all_news = Alcotest.list news

(* What [s] can get without waiting. *)
let rec poll_all s : _ Hub.news list =
  match Hub.poll s with
  | None -> []
  | Some Closed -> [ Closed ]
  | Some news -> news :: poll_all s

let messages from until : _ Hub.news list =
  List.init (until - from + 1) (fun i -> Hub.Message (from + i))

let publish_all hub from until =
  for i = from to until do Hub.publish hub i done

(* -- without waiting -------------------------------------------------------- *)

let everybody_gets_everything () =
  let hub = Hub.create () in
  Hub.publish hub 0;
  let first = Hub.subscribe hub in
  publish_all hub 1 3;
  let second = Hub.subscribe hub in
  publish_all hub 4 5;
  Alcotest.check all_news "since the first came" (messages 1 5) (poll_all first);
  Alcotest.check all_news "since the second came" (messages 4 5) (poll_all second);
  Alcotest.check all_news "once" [] (poll_all first)

let too_slow () =
  let hub = Hub.create ~keep:3 () in
  let slow = Hub.subscribe hub in
  publish_all hub 1 3;
  let still_in_time = Hub.subscribe ~recent:3 hub in
  Alcotest.check all_news "as many as are kept" (messages 1 3) (poll_all still_in_time);
  publish_all hub 4 10;
  Alcotest.check all_news "seven are gone" (Missed 7 :: messages 8 10) (poll_all slow);
  Hub.publish hub 11;
  Alcotest.check all_news "and then in time again" (messages 11 11) (poll_all slow)

let recent_messages () =
  let hub = Hub.create ~keep:3 () in
  let check name expected recent =
    Alcotest.check all_news name expected (poll_all (Hub.subscribe ~recent hub))
  in
  check "nothing yet" [] 2;
  publish_all hub 1 2;
  check "fewer than asked for" (messages 1 2) 3;
  publish_all hub 3 9;
  check "two" (messages 8 9) 2;
  check "no more than are kept" (messages 7 9) 100;
  check "none" [] 0;
  let s = Hub.subscribe ~recent:(-1) hub in
  Hub.publish hub 10;
  Alcotest.check all_news "less than none" (messages 10 10) (poll_all s)

let the_end () =
  let hub = Hub.create () in
  let s = Hub.subscribe hub in
  publish_all hub 1 2;
  Hub.close hub;
  Hub.publish hub 3;
  Alcotest.check all_news "what came before, and the end" (messages 1 2 @ [ Closed ]) (poll_all s);
  Alcotest.check all_news "the end again" [ Closed ] (poll_all s);
  Alcotest.check all_news "for somebody new" [ Closed ] (poll_all (Hub.subscribe hub));
  Hub.close hub

let nothing_to_keep () =
  Alcotest.check_raises "keep:0" (Invalid_argument "Hub.create: keep must be at least 1") (fun () ->
    ignore (Hub.create ~keep:0 () : int Hub.t))

(* -- coming back ------------------------------------------------------------ *)

let resumed hub position = Option.map poll_all (Hub.resume hub position)
let check_resumed = Alcotest.(check (option all_news))

let coming_back () =
  let hub = Hub.create ~keep:3 () in
  let s = Hub.subscribe hub in
  let positions =
    List.init 6 (fun i ->
      let position = Hub.position s in
      Hub.publish hub (i + 1);
      Alcotest.check all_news "the next" (messages (i + 1) (i + 1)) (poll_all s);
      position)
  in
  List.iteri
    (fun seen position ->
      check_resumed (Printf.sprintf "after %d" seen)
        (if seen < 3 then None else Some (messages (seen + 1) 6))
        (resumed hub position))
    positions;
  check_resumed "with nothing missed" (Some []) (resumed hub (Hub.position s));
  Hub.close hub;
  check_resumed "after the end" (Some [ Closed ]) (resumed hub (Hub.position s))

(* A client can send anything, also the position it had in the hub of the
   process before. *)
let not_a_position () =
  let hub = Hub.create () in
  publish_all hub 1 20;
  let here = Hub.position (Hub.subscribe hub) in
  let name = List.hd (String.split_on_char '-' here) in
  check_resumed "the position itself" (Some []) (resumed hub here);
  check_resumed "ten back" (Some (messages 11 20)) (resumed hub (name ^ "-10"));
  let other = Hub.create () in
  publish_all other 1 20;
  List.iter
    (fun position -> check_resumed (Printf.sprintf "%S" position) None (resumed hub position))
    [ Hub.position (Hub.subscribe other); ""; "-"; "10"; "-10"; name; name ^ "-"; name ^ "-21";
      name ^ "--1"; name ^ "-+10"; name ^ "-010"; name ^ "-0xa"; name ^ "-1_0"; name ^ "-10 ";
      name ^ "-10-10"; " " ^ name ^ "-10"; String.uppercase_ascii (name ^ "a") ^ "-10";
      name ^ "-99999999999999999999" ]

let safe_in_a_header () =
  let position = Hub.position (Hub.subscribe (Hub.create ())) in
  Alcotest.(check bool) position true
    (String.for_all (function 'a' .. 'z' | '0' .. '9' | '-' -> true | _ -> false) position)

(* -- against a list --------------------------------------------------------- *)

type step =
  | Publish
  | Subscribe of int  (* recent *)
  | Poll of int  (* by which subscriber *)
  | Resume of int  (* from the position of which subscriber *)
  | Close

let show_step = function
  | Publish -> "Publish"
  | Subscribe n -> Printf.sprintf "Subscribe %d" n
  | Poll n -> Printf.sprintf "Poll %d" n
  | Resume n -> Printf.sprintf "Resume %d" n
  | Close -> "Close"

(* A hub that never forgets. A subscriber has its number of messages seen. *)
let as_a_list_would (keep, steps) =
  let hub = Hub.create ~keep () in
  let published = ref 0 and closed = ref false in
  let subscribers = ref [||] in
  let add s seen = subscribers := Array.append !subscribers [| s, ref seen |] in
  let nth n = !subscribers.(n mod Array.length !subscribers) in
  let gone () = max 0 (!published - keep) in
  let step = function
    | Publish ->
      Hub.publish hub (!published + 1);
      if not !closed then incr published;
      true
    | Subscribe recent ->
      add (Hub.subscribe ~recent hub) (max (gone ()) (!published - recent));
      true
    | Close ->
      Hub.close hub;
      closed := true;
      true
    | (Poll _ | Resume _) when !subscribers = [||] -> true
    | Poll n ->
      let s, seen = nth n in
      let expected : int Hub.news option =
        if !seen < gone () then begin
          let missed = gone () - !seen in
          seen := gone ();
          Some (Missed missed)
        end
        else if !seen < !published then begin
          incr seen;
          Some (Message !seen)
        end
        else if !closed then Some Closed
        else None
      in
      Hub.poll s = expected
    | Resume n -> (
      let s, seen = nth n in
      match Hub.resume hub (Hub.position s) with
      | None -> !seen < gone ()
      | Some again ->
        add again !seen;
        !seen >= gone ())
  in
  List.for_all step steps

let model =
  let open QCheck2 in
  let small = Gen.int_range 0 5 in
  let publish = Gen.pure Publish and poll = Gen.map (fun n -> Poll n) small in
  let step =
    Gen.oneof
      [ publish; publish; publish; poll; poll; poll; Gen.map (fun n -> Subscribe n) small;
        Gen.map (fun n -> Resume n) small ]
  in
  Test.make ~name:"any order of calls" ~count:2000
    ~print:(fun (keep, steps) ->
      Printf.sprintf "keep:%d %s" keep (String.concat "; " (List.map show_step steps)))
    (* The end comes once, and most steps come before it. *)
    Gen.(
      map
        (fun (keep, before, after) -> keep, before @ (Close :: after))
        (triple (int_range 1 4) (list_size (int_range 0 60) step) (list_size (int_range 0 10) step)))
    as_a_list_would

(* -- waiting ---------------------------------------------------------------- *)

let waiting () =
  Eio_mock.Backend.run @@ fun () ->
  let hub = Hub.create () in
  let s = Hub.subscribe hub in
  let got = ref [] in
  let take () = got := Hub.next s :: !got in
  Eio.Fiber.both
    (fun () -> take (); take (); take (); take ())
    (fun () ->
      Eio.Fiber.yield ();
      Alcotest.check all_news "nobody has said anything" [] !got;
      Hub.publish hub 1;
      Eio.Fiber.yield ();
      Alcotest.check all_news "the one that was waited for" (messages 1 1) !got;
      publish_all hub 2 3;
      Eio.Fiber.yield ();
      Alcotest.(check int) "it waits again" 3 (List.length !got);
      Hub.close hub);
  Alcotest.check all_news "all, and the end" (messages 1 3 @ [ Closed ]) (List.rev !got)

let sharing_a_subscription () =
  Eio_mock.Backend.run @@ fun () ->
  let hub = Hub.create () in
  let s = Hub.subscribe hub in
  let got = ref [] in
  let take () =
    let news = Hub.next s in
    got := news :: !got
  in
  Eio.Fiber.all
    [ take; take;
      (fun () ->
        Eio.Fiber.yield ();
        Hub.publish hub 1;
        Eio.Fiber.yield ();
        Alcotest.check all_news "one of them has it" (messages 1 1) !got;
        Hub.publish hub 2) ];
  Alcotest.check all_news "and the other the next" (messages 1 2) (List.rev !got)

let giving_up () =
  Eio_mock.Backend.run @@ fun () ->
  let hub = Hub.create () in
  let s = Hub.subscribe hub in
  Eio.Fiber.first (fun () -> ignore (Hub.next s : int Hub.news)) Eio.Fiber.yield;
  Hub.publish hub 1;
  Alcotest.check news "the message is still there" (Message 1) (Hub.next s)

(* Two domains, and each message is published when the one before has arrived.
   So now and then the signal comes between the look of the one who waits and
   its wait, and if it got lost there, nothing would ever come again. *)
let signals_between_domains () =
  let hub = Hub.create () in
  let s = Hub.subscribe hub in
  let arrived = Atomic.make 0 and over = Atomic.make false in
  let rec publish i =
    while Atomic.get arrived < i - 1 && not (Atomic.get over) do Domain.cpu_relax () done;
    if not (Atomic.get over) then begin
      for _ = 1 to i mod 100 do Domain.cpu_relax () done;
      Hub.publish hub i;
      publish (i + 1)
    end
  in
  let publisher = Domain.spawn (fun () -> publish 1) in
  Fun.protect
    ~finally:(fun () -> Atomic.set over true; Domain.join publisher)
    (fun () ->
      Eio_main.run @@ fun env ->
      let clock = Eio.Stdenv.clock env in
      let until = Eio.Time.now clock +. 0.5 in
      let rec take i =
        Alcotest.check news "the next" (Message i) (Hub.next s);
        Atomic.set arrived i;
        if Eio.Time.now clock < until then take (i + 1)
      in
      (* The domain never goes to sleep: that would take longer than all the
         rest, and leave time for a few messages only. *)
      let rec stay_awake () = Eio.Fiber.yield (); stay_awake () in
      match
        Eio.Time.with_timeout clock 20. (fun () ->
          Ok (Eio.Fiber.first (fun () -> take 1) stay_awake))
      with
      | Ok () -> ()
      | Error `Timeout -> Alcotest.failf "nothing after message %d" (Atomic.get arrived))

(* Everybody publishes and takes as fast as they can. *)
let several_domains () =
  let each = 3000 and publishers = 2 and subscribers = 2 in
  let total = each * publishers in
  let hub = Hub.create ~keep:total () in
  let start = Atomic.make 0 in
  let all_ready () =
    Atomic.incr start;
    while Atomic.get start < publishers + subscribers do Domain.cpu_relax () done
  in
  let publisher id () =
    all_ready ();
    for i = 1 to each do
      Hub.publish hub (id, i);
      if i mod 7 = 0 then Domain.cpu_relax ()
    done
  in
  let subscriber () =
    let s = Hub.subscribe hub in
    all_ready ();
    Eio_main.run @@ fun env ->
    Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 60. @@ fun () ->
    List.init total (fun _ ->
      match Hub.next s with
      | Message m -> m
      | (Missed _ | Closed) as other ->
        Alcotest.failf "%a" (pp_news Fmt.(Dump.pair int int)) other)
  in
  let reading = List.init subscribers (fun _ -> Domain.spawn subscriber) in
  List.iter Domain.join (List.init publishers (fun id -> Domain.spawn (publisher id)));
  let seen = List.map Domain.join reading in
  let first = List.hd seen in
  List.iter
    (fun other -> Alcotest.(check bool) "all subscribers see the same order" true (first = other))
    seen;
  for id = 0 to publishers - 1 do
    Alcotest.(check (list int)) "each publisher's messages, in its order"
      (List.init each succ)
      (List.filter_map (fun (from, i) -> if from = id then Some i else None) first)
  done

let () =
  let case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "Hub"
    [ ( "messages",
        [ case "everybody gets everything" everybody_gets_everything;
          case "too slow" too_slow;
          case "recent messages" recent_messages;
          case "the end" the_end;
          case "nothing to keep" nothing_to_keep;
          QCheck_alcotest.to_alcotest model ] );
      ( "coming back",
        [ case "to any position" coming_back;
          case "with something else" not_a_position;
          case "a position is safe in a header" safe_in_a_header ] );
      ( "waiting",
        [ case "for a message" waiting;
          case "and giving up" giving_up;
          case "with others" sharing_a_subscription;
          case "for another domain" signals_between_domains;
          case "in several domains" several_domains ] ) ]
