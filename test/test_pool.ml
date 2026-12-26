(** Kirin.Pool.

    Most tests run on [Eio_mock.Backend] with a mock clock: time passes when a
    test says so, and a pool that forgets to wake somebody ends in
    [Deadlock_detected] instead of a hanging test. They run twice, with and
    without [domain_mgr]. The mock domain manager stays in the domain of the
    test, as the mock clock belongs to one domain. *)

open Alcotest
module Pool = Kirin.Pool

(* {1 A server that keeps track of its connections} *)

type connection = {
  id : int;
  mutable unread : string list;  (* asked, but the answer was not read yet *)
}

type server = {
  mutable opened : int list;  (* ids, the last one first *)
  mutable closed : int list;
  mutable refuse : string option;  (* the answer to the next [connect]s *)
}

let server () = { opened = []; closed = []; refuse = None }

let connect server ~sw =
  match server.refuse with
  | Some reason -> Error reason
  | None ->
    let id = List.length server.opened + 1 in
    server.opened <- id :: server.opened;
    Eio.Switch.on_release sw (fun () -> server.closed <- id :: server.closed);
    Ok { id; unread = [] }

let opened server = List.rev server.opened
let closed server = List.rev server.closed

(* {1 Running a test} *)

type opens_in = This_domain | Own_domain

type setting = {
  clock : Eio_mock.Clock.Mono.t;
  opens_in : opens_in;
}

let run f opens_in () =
  Eio_mock.Backend.run @@ fun () ->
  f { clock = Eio_mock.Clock.Mono.make (); opens_in }

let create t ~sw =
  let domain_mgr =
    match t.opens_in with
    | This_domain -> None
    | Own_domain -> Some (Eio_mock.Domain_manager.create ())
  in
  Pool.create ~sw ~clock:t.clock ?domain_mgr

let with_pool ?min_size ?max_size ?idle_timeout ?max_age ?acquire_timeout ?check server t f =
  Eio.Switch.run @@ fun sw ->
  f (create t ~sw ?min_size ?max_size ?idle_timeout ?max_age ?acquire_timeout ?check
       (connect server))

(* Let every fiber run until it has to wait. *)
let settle () = for _ = 1 to 20 do Eio.Fiber.yield () done

let span seconds = Option.get (Mtime.Span.of_float_ns (seconds *. 1e9))

let pass t seconds =
  Eio_mock.Clock.Mono.set_time t.clock
    (Option.get (Mtime.add_span (Eio.Time.Mono.now t.clock) (span seconds)));
  settle ()

let sleep t seconds = Eio.Time.Mono.sleep t.clock seconds

(* What [f] writes to the log. *)
let logged f =
  let path = Filename.temp_file "kirin_test" ".log" in
  Fun.protect
    ~finally:(fun () -> Sys.remove path)
    (fun () ->
      Out_channel.with_open_bin path (fun output ->
        Kirin.Logger.configure ~output ();
        Fun.protect ~finally:(fun () -> Kirin.Logger.configure ~output:stderr ()) f);
      In_channel.with_open_bin path In_channel.input_all)

let check_logged what wanted log =
  let found =
    match Str.search_forward (Str.regexp_string wanted) log 0 with
    | (_ : int) -> true
    | exception Not_found -> false
  in
  check bool (Printf.sprintf "%s: %S in %S" what wanted log) true found

let show_error = Format.asprintf "%a" (Pool.pp_error Format.pp_print_string)
let error = testable (Pool.pp_error Format.pp_print_string) ( = )
let answer = result int error

let stats =
  testable
    (fun ppf (s : Pool.stats) ->
      Format.fprintf ppf "idle %d, lent %d, opening %d, waiting %d" s.idle s.lent s.opening
        s.waiting)
    ( = )

let id connection = connection.id

(* Borrow a connection in a fiber of its own and hold it until the returned
   function is called. *)
let hold ~sw pool =
  let release, set_release = Eio.Promise.create () in
  let borrowed, set_borrowed = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
    match
      Pool.use pool (fun connection ->
        Eio.Promise.resolve set_borrowed connection.id;
        Eio.Promise.await release)
    with
    | Ok () -> ()
    | Error error -> failf "hold: %s" (show_error error));
  settle ();
  ignore (Eio.Promise.await borrowed : int);
  fun () -> Eio.Promise.resolve set_release (); settle ()

(* {1 Lending} *)

let test_opens_on_demand_and_reuses =
  run @@ fun t ->
  let server = server () in
  with_pool server t @@ fun pool ->
  check (list int) "nothing is open before the first use" [] (opened server);
  check answer "first use" (Ok 1) (Pool.use pool id);
  check answer "second use" (Ok 1) (Pool.use pool id);
  check stats "one idle connection" { idle = 1; lent = 0; opening = 0; waiting = 0 }
    (Pool.stats pool)

let test_never_more_than_max_size =
  run @@ fun t ->
  let server = server () in
  with_pool ~max_size:2 server t @@ fun pool ->
  Eio.Switch.run @@ fun sw ->
  let release_1 = hold ~sw pool and release_2 = hold ~sw pool in
  let third = Eio.Fiber.fork_promise ~sw (fun () -> Pool.use pool id) in
  settle ();
  check stats "the third caller waits" { idle = 0; lent = 2; opening = 0; waiting = 1 }
    (Pool.stats pool);
  release_2 ();
  check answer "it gets the connection that came back" (Ok 2) (Eio.Promise.await_exn third);
  release_1 ();
  check (list int) "two connections were enough" [ 1; 2 ] (opened server)

let test_waiters_are_served_in_order =
  run @@ fun t ->
  let server = server () in
  with_pool ~max_size:1 server t @@ fun pool ->
  let served = ref [] in
  Eio.Switch.run (fun sw ->
    let release = hold ~sw pool in
    for caller = 1 to 5 do
      Eio.Fiber.fork ~sw (fun () ->
        ignore (Pool.use pool (fun _ -> served := caller :: !served) : (unit, _) result))
    done;
    settle ();
    release ());
  check (list int) "first come, first served" [ 1; 2; 3; 4; 5 ] (List.rev !served)

(* {1 A borrower that does not finish} *)

(* Like a protocol without request numbers: an answer belongs to the oldest
   question that nobody read an answer for. *)
let ask connection question ~wait =
  connection.unread <- connection.unread @ [ question ];
  wait ();
  match connection.unread with
  | [] -> fail "no answer"
  | first :: rest ->
    connection.unread <- rest;
    "answer to " ^ first

let test_cancelled_borrower_closes_the_connection =
  run @@ fun t ->
  let server = server () in
  with_pool ~max_size:1 server t @@ fun pool ->
  Eio.Fiber.both
    (fun () ->
      let first =
        Eio.Time.Timeout.run (Eio.Time.Timeout.seconds t.clock 5.0) (fun () ->
          Ok (Pool.use pool (fun connection ->
            ask connection "user 1" ~wait:Eio.Fiber.await_cancel)))
      in
      check bool "the first caller is cancelled" true (first = Error `Timeout))
    (fun () -> settle (); pass t 5.0);
  settle ();
  check (list int) "its connection is closed" [ 1 ] (closed server);
  check (result string error) "the next caller gets the answer to its own question"
    (Ok "answer to user 2")
    (Pool.use pool (fun connection -> ask connection "user 2" ~wait:ignore))

exception Handler_bug

let test_raising_borrower_closes_the_connection =
  run @@ fun t ->
  let server = server () in
  with_pool ~max_size:1 server t @@ fun pool ->
  check_raises "the exception reaches the caller" Handler_bug (fun () ->
    ignore (Pool.use pool (fun _ -> raise Handler_bug)));
  check answer "the next caller gets another connection" (Ok 2) (Pool.use pool id);
  check (list int) "the first one is closed" [ 1 ] (closed server)

(* {1 Waiting has a limit} *)

let test_waiting_times_out =
  run @@ fun t ->
  let server = server () in
  with_pool ~max_size:1 ~acquire_timeout:5.0 server t @@ fun pool ->
  Eio.Switch.run @@ fun sw ->
  let release = hold ~sw pool in
  let second = Eio.Fiber.fork_promise ~sw (fun () -> Pool.use pool id) in
  let third = Eio.Fiber.fork_promise ~sw (fun () -> Pool.use ~acquire_timeout:2.0 pool id) in
  settle ();
  pass t 1.0;
  check int "both wait after 1 s" 2 (Pool.stats pool).waiting;
  pass t 1.0;
  check answer "a call can have a limit of its own" (Error Pool.Timeout)
    (Eio.Promise.await_exn third);
  pass t 2.0;
  check int "the other one still waits after 4 s" 1 (Pool.stats pool).waiting;
  pass t 1.0;
  check answer "the caller is told" (Error Pool.Timeout) (Eio.Promise.await_exn second);
  release ();
  check stats "nobody waits and nothing is lost" { idle = 1; lent = 0; opening = 0; waiting = 0 }
    (Pool.stats pool)

let test_cancelled_waiter_gives_up_its_place =
  run @@ fun t ->
  let server = server () in
  with_pool ~max_size:1 server t @@ fun pool ->
  Eio.Switch.run @@ fun sw ->
  let release = hold ~sw pool in
  let give_up, set_give_up = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
    Eio.Fiber.first
      (fun () -> Eio.Promise.await give_up)
      (fun () -> ignore (Pool.use pool id)));
  let patient = Eio.Fiber.fork_promise ~sw (fun () -> Pool.use pool id) in
  settle ();
  Eio.Promise.resolve set_give_up ();
  settle ();
  check int "one caller is left waiting" 1 (Pool.stats pool).waiting;
  release ();
  check answer "the other one is served" (Ok 1) (Eio.Promise.await_exn patient)

(* The connection is handed over and the waiter is cancelled before it runs. *)
let test_waiter_cancelled_when_it_is_served acquire_timeout =
  run @@ fun t ->
  let server = server () in
  with_pool ~max_size:1 ~acquire_timeout server t @@ fun pool ->
  let context = ref None in
  Eio.Switch.run (fun sw ->
    let release, set_release = Eio.Promise.create () in
    Eio.Fiber.fork ~sw (fun () ->
      ignore (Pool.use pool (fun _ -> Eio.Promise.await release)
              : (unit, _) result);
      (* The waiter has the connection now, but did not run yet. *)
      Option.iter (fun c -> Eio.Cancel.cancel c Exit) !context);
    settle ();
    Eio.Fiber.fork ~sw (fun () ->
      match
        Eio.Cancel.sub (fun c ->
          context := Some c;
          ignore (Pool.use pool (fun _ -> fail "a cancelled caller was served") : (unit, _) result))
      with
      | () -> fail "the cancellation is lost"
      | exception Eio.Cancel.Cancelled Exit -> ());
    settle ();
    Eio.Promise.resolve set_release ());
  check answer "the next caller gets the connection" (Ok 1) (Pool.use pool id)

let test_caller_that_was_cancelled_before =
  run @@ fun t ->
  let server = server () in
  with_pool server t @@ fun pool ->
  check answer "a connection is open" (Ok 1) (Pool.use pool id);
  (match
     Eio.Cancel.sub (fun c ->
       Eio.Cancel.cancel c Exit;
       ignore (Pool.use pool (fun _ -> fail "a cancelled caller was served") : (unit, _) result))
   with
   | () -> fail "the cancellation is lost"
   | exception Eio.Cancel.Cancelled Exit -> ());
  check answer "the next caller gets it" (Ok 1) (Pool.use pool id)

(* {1 Opening} *)

let test_connect_error_reaches_the_caller =
  run @@ fun t ->
  let server = server () in
  server.refuse <- Some "connection refused";
  with_pool ~max_size:1 server t @@ fun pool ->
  check answer "the error is typed" (Error (Pool.Connect "connection refused"))
    (Pool.use pool id);
  server.refuse <- None;
  check answer "the next caller tries again" (Ok 1) (Pool.use pool id)

(* An attempt at a server that cannot be reached takes until its time limit.
   Nobody waits for more than one of them. *)
let test_connect_error_reaches_all_who_wait =
  run @@ fun t ->
  let attempts = ref 0 in
  Eio.Switch.run @@ fun sw ->
  let pool =
    create t ~sw ~max_size:2 (fun ~sw:_ : (int, string) result ->
      incr attempts;
      sleep t 5.0;
      Error "no route to host")
  in
  let callers = List.init 5 (fun _ -> Eio.Fiber.fork_promise ~sw (fun () -> Pool.use pool Fun.id)) in
  settle ();
  pass t 5.0;
  check int "attempts" (match t.opens_in with This_domain -> 2 | Own_domain -> 1) !attempts;
  List.iter
    (fun caller ->
      check bool "every caller has an answer" true (Eio.Promise.is_resolved caller);
      check answer "the error" (Error (Pool.Connect "no route to host"))
        (Eio.Promise.await_exn caller))
    callers

let test_how_many_open_at_once =
  run @@ fun t ->
  Eio.Switch.run @@ fun sw ->
  let pool =
    create t ~sw ~max_size:3 (fun ~sw:_ : (unit, unit) result -> sleep t 1.0; Ok ())
  in
  let release, set_release = Eio.Promise.create () in
  for _ = 1 to 3 do
    Eio.Fiber.fork ~sw (fun () ->
      ignore (Pool.use pool (fun () -> Eio.Promise.await release) : (unit, _) result))
  done;
  settle ();
  let at_once = match t.opens_in with This_domain -> 3 | Own_domain -> 1 in
  check stats "at first" { idle = 0; lent = 0; opening = at_once; waiting = 3 } (Pool.stats pool);
  for _ = 1 to 3 do pass t 1.0 done;
  check stats "in the end" { idle = 0; lent = 3; opening = 0; waiting = 0 } (Pool.stats pool);
  Eio.Promise.resolve set_release ()

(* What [connect] tied to its switch may fail to close. The caller asked for a
   connection, and why it did not get one is what it has to know. *)
let test_failed_cleanup_does_not_hide_the_error =
  run @@ fun t ->
  let log =
    logged (fun () ->
      Eio.Switch.run @@ fun sw ->
      let pool =
        create t ~sw (fun ~sw : (int, string) result ->
          Eio.Switch.on_release sw (fun () -> raise Handler_bug);
          Error "wrong password")
      in
      check answer "what connect returned" (Error (Pool.Connect "wrong password"))
        (Pool.use pool Fun.id);
      settle ())
  in
  check_logged "the other failure" "Handler_bug" log

let test_error_that_nobody_waits_for =
  run @@ fun t ->
  let log pp_connect_error =
    logged (fun () ->
      Eio.Switch.run @@ fun sw ->
      let pool =
        create t ~sw ~min_size:1 ?pp_connect_error (fun ~sw:_ : (int, string) result ->
          Error "wrong password")
      in
      settle ();
      check int "nothing is open" 0 (Pool.stats pool).idle)
  in
  check_logged "with a printer" "cannot open a connection: wrong password"
    (log (Some Format.pp_print_string));
  check_logged "without" "cannot open a connection: connect returned an error" (log None)

let test_connect_exception_reaches_the_caller =
  run @@ fun t ->
  let failures = ref 1 in
  Eio.Switch.run @@ fun sw ->
  let pool =
    create t ~sw ~max_size:1 (fun ~sw:_ ->
      if !failures > 0 then (decr failures; raise Handler_bug) else Ok 7)
  in
  check_raises "raised in the caller" Handler_bug (fun () -> ignore (Pool.use pool Fun.id));
  check bool "the pool goes on" true (Pool.use pool Fun.id = (Ok 7 : (int, unit Pool.error) result))

(* A connection that takes long to open must not hold up a caller that can use
   one that comes back, nor [stats]. *)
let test_slow_connect_blocks_nobody =
  run @@ fun t ->
  let slow, finish = Eio.Promise.create () in
  let count = ref 0 in
  Eio.Switch.run @@ fun sw ->
  let pool =
    create t ~sw ~max_size:2 (fun ~sw:_ : (int, unit) result ->
      incr count;
      let id = !count in
      if id = 2 then Eio.Promise.await slow;
      Ok id)
  in
  let release, set_release = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
    ignore (Pool.use pool (fun _ -> Eio.Promise.await release)));
  settle ();
  let second = Eio.Fiber.fork_promise ~sw (fun () -> Pool.use pool Fun.id) in
  settle ();
  check stats "the second connection is being opened"
    { idle = 0; lent = 1; opening = 1; waiting = 1 } (Pool.stats pool);
  Eio.Promise.resolve set_release ();
  check bool "the caller takes the first one, which came back" true
    (Eio.Promise.await_exn second = Ok 1);
  Eio.Promise.resolve finish ();
  settle ();
  check int "the slow one is kept" 2 (Pool.stats pool).idle

(* {1 The fiber of the pool} *)

let test_min_size_is_opened_at_once_and_kept =
  run @@ fun t ->
  let server = server () in
  with_pool ~min_size:2 ~idle_timeout:60.0 server t @@ fun pool ->
  settle ();
  check (list int) "opened without a caller" [ 1; 2 ] (opened server);
  pass t 600.0;
  check (list int) "not closed when idle" [] (closed server);
  (match Pool.use pool (fun _ -> raise Handler_bug) with
   | (_ : (unit, _) result) -> fail "expected an exception"
   | exception Handler_bug -> ());
  settle ();
  check int "a lost one is replaced" 2 (Pool.stats pool).idle

let test_min_size_is_retried =
  run @@ fun t ->
  let server = server () in
  server.refuse <- Some "still starting";
  with_pool ~min_size:1 server t @@ fun pool ->
  settle ();
  server.refuse <- None;
  check int "nothing opened yet" 0 (Pool.stats pool).idle;
  pass t 1.0;
  check int "opened one second later" 1 (Pool.stats pool).idle

let test_idle_connections_are_closed =
  run @@ fun t ->
  let server = server () in
  with_pool ~min_size:1 ~idle_timeout:60.0 server t @@ fun pool ->
  Eio.Switch.run (fun sw ->
    let release_1 = hold ~sw pool and release_2 = hold ~sw pool and release_3 = hold ~sw pool in
    release_1 (); release_2 (); release_3 ());
  pass t 59.0;
  check int "all of them are kept for 60 s" 3 (Pool.stats pool).idle;
  pass t 1.0;
  check int "then only min_size is left" 1 (Pool.stats pool).idle;
  check int "and the others are closed" 2 (List.length (closed server))

let test_use_postpones_the_idle_timeout =
  run @@ fun t ->
  let server = server () in
  with_pool ~idle_timeout:60.0 server t @@ fun pool ->
  check answer "used at 0 s" (Ok 1) (Pool.use pool id);
  pass t 50.0;
  check answer "used at 50 s" (Ok 1) (Pool.use pool id);
  pass t 50.0;
  check (list int) "open at 100 s" [] (closed server);
  pass t 10.0;
  check (list int) "closed at 110 s" [ 1 ] (closed server)

let test_old_connections_are_closed =
  run @@ fun t ->
  let server = server () in
  with_pool ~max_age:100.0 server t @@ fun pool ->
  Eio.Switch.run (fun sw ->
    let release = hold ~sw pool in
    pass t 150.0;
    check (list int) "not while it is lent" [] (closed server);
    release ());
  check (list int) "when it comes back" [ 1 ] (closed server);
  check answer "a new one takes its place" (Ok 2) (Pool.use pool id);
  pass t 100.0;
  check (list int) "or when it is idle" [ 1; 2 ] (closed server)

(* {1 Connections that break} *)

let test_check_before_lending =
  run @@ fun t ->
  let server = server () in
  let dead = ref [] in
  with_pool ~check:(fun connection -> not (List.mem connection.id !dead)) server t
  @@ fun pool ->
  Eio.Switch.run (fun sw ->
    let release_1 = hold ~sw pool and release_2 = hold ~sw pool in
    release_1 (); release_2 ());
  dead := [ 1; 2 ];
  check answer "a working connection" (Ok 3) (Pool.use pool id);
  check (list int) "the dead one is closed" [ 2 ] (closed server)

(* A check of a connection that a firewall has forgotten: no answer comes, and
   it ends with its time limit. *)
let silent t ids connection =
  if List.mem connection.id ids then (sleep t 5.0; false) else true

let test_one_check_for_each_caller =
  run @@ fun t ->
  let server = server () in
  with_pool ~max_size:3 ~check:(silent t [ 1; 2; 3 ]) server t
  @@ fun pool ->
  Eio.Switch.run @@ fun sw ->
  let releases = List.init 3 (fun _ -> hold ~sw pool) in
  List.iter (fun release -> release ()) releases;
  let caller = Eio.Fiber.fork_promise ~sw (fun () -> Pool.use pool id) in
  settle ();
  pass t 5.0;
  check bool "served after one check" true (Eio.Promise.is_resolved caller);
  check answer "with a new connection" (Ok 4) (Eio.Promise.await_exn caller)

let test_failed_check_keeps_the_place_in_line =
  run @@ fun t ->
  let server = server () in
  with_pool ~max_size:2 ~check:(silent t [ 2 ]) server t @@ fun pool ->
  let served = ref [] in
  let caller name = ignore (Pool.use pool (fun _ -> served := name :: !served) : (unit, _) result) in
  Eio.Switch.run (fun sw ->
    let release_1 = hold ~sw pool and release_2 = hold ~sw pool in
    release_2 ();
    Eio.Fiber.fork ~sw (fun () -> caller "first");
    Eio.Fiber.fork ~sw (fun () -> caller "second");
    settle ();
    pass t 5.0;
    release_1 ());
  check (list string) "first come, first served" [ "first"; "second" ] (List.rev !served)

let test_check_that_raises =
  run @@ fun t ->
  let server = server () in
  let broken = ref false in
  with_pool ~check:(fun _ -> if !broken then raise Handler_bug else true) server t
  @@ fun pool ->
  check answer "first use" (Ok 1) (Pool.use pool id);
  broken := true;
  check_raises "the exception reaches the caller" Handler_bug (fun () ->
    ignore (Pool.use pool id));
  settle ();
  check stats "the connection is not lost in between"
    { idle = 0; lent = 0; opening = 0; waiting = 0 } (Pool.stats pool);
  check (list int) "it is closed" [ 1 ] (closed server)

(* A client with a reader fiber: when the reader fails, the connection is of no
   use any more. *)
let test_failed_fiber_of_a_connection =
  run @@ fun t ->
  let resets = Array.init 2 (fun _ -> Eio.Promise.create ()) in
  let count = ref 0 in
  Eio.Switch.run @@ fun sw ->
  let pool =
    create t ~sw (fun ~sw : (int, unit) result ->
      let id = !count in
      incr count;
      if id < Array.length resets then
        Eio.Fiber.fork ~sw (fun () ->
          Eio.Promise.await (fst resets.(id));
          failwith "reset by peer");
      Ok id)
  in
  let reset id = Eio.Promise.resolve (snd resets.(id)) (); settle () in
  check bool "first use" true (Pool.use pool Fun.id = Ok 0);
  reset 0;
  check bool "not lent again when it failed while it was idle" true
    (Pool.use pool (fun id -> reset 1; id) = Ok 1);
  check bool "nor when it failed while it was lent" true (Pool.use pool Fun.id = Ok 2)

(* {1 The end of the switch} *)

let test_end_of_the_switch =
  run @@ fun t ->
  let server = server () in
  let release, set_release = Eio.Promise.create () in
  let borrowed, set_borrowed = Eio.Promise.create () in
  let pool_ended = ref false in
  let waiting_caller = ref (Ok 0) in
  let the_pool = ref None in
  Eio.Switch.run @@ fun outer ->
  let end_pool, set_end_pool = Eio.Promise.create () in
  Eio.Fiber.fork ~sw:outer (fun () ->
    with_pool ~max_size:2 server t (fun pool ->
      the_pool := Some pool;
      Eio.Promise.await end_pool);
    pool_ended := true);
  let pool = Option.get !the_pool in
  (* One connection is idle, one is lent for a long time, nobody waits yet. *)
  Eio.Fiber.fork ~sw:outer (fun () ->
    ignore (Pool.use pool (fun connection ->
      Eio.Promise.resolve set_borrowed connection.id;
      Eio.Promise.await release) : (unit, _) result));
  settle ();
  let first = Eio.Promise.await borrowed in
  let release_second = hold ~sw:outer pool in
  Eio.Fiber.fork ~sw:outer (fun () -> waiting_caller := Pool.use pool id);
  settle ();
  check int "a third caller waits" 1 (Pool.stats pool).waiting;
  Eio.Promise.resolve set_end_pool ();
  settle ();
  check answer "it is told that the pool is closed" (Error Pool.Closed) !waiting_caller;
  check answer "so is a later one" (Error Pool.Closed) (Pool.use pool id);
  check (list int) "lent connections are not closed under the borrower" [] (closed server);
  check bool "and the switch waits for them" false !pool_ended;
  release_second ();
  Eio.Promise.resolve set_release ();
  settle ();
  check (slist int compare) "closed when they come back" [ first; first + 1 ] (closed server);
  check bool "then the switch ends" true !pool_ended

let test_pool_does_not_keep_the_switch_open =
  run @@ fun t ->
  let server = server () in
  with_pool ~min_size:2 server t (fun _ -> settle ());
  check (slist int compare) "idle connections are closed" [ 1; 2 ] (closed server)

let test_switch_that_fails =
  run @@ fun t ->
  let server = server () in
  check_raises "the failure of the switch is what the caller sees" Handler_bug (fun () ->
    with_pool ~min_size:1 server t (fun pool ->
      settle ();
      ignore (Pool.use pool (fun _ -> raise Handler_bug))));
  check (list int) "every connection is closed" (opened server) (closed server)

(* {1 Settings} *)

let test_switch_that_was_cancelled =
  run @@ fun t ->
  match
    Eio.Switch.run (fun sw ->
      Eio.Switch.fail sw Handler_bug;
      match create t ~sw (connect (server ())) with
      | (_ : (connection, string) Pool.t) -> fail "a pool that would never open a connection"
      | exception Eio.Cancel.Cancelled Handler_bug -> ())
  with
  | () -> fail "the switch did not fail"
  | exception Handler_bug -> ()

let test_invalid_settings =
  run @@ fun t ->
  Eio.Switch.run @@ fun sw ->
  let refused name create =
    match create (connect (server ())) with
    | (_ : (connection, string) Pool.t) -> failf "%s was accepted" name
    | exception Invalid_argument _ -> ()
  in
  refused "max_size 0" (create t ~sw ~max_size:0);
  refused "min_size -1" (create t ~sw ~min_size:(-1));
  refused "min_size above max_size" (create t ~sw ~min_size:3 ~max_size:2);
  refused "idle_timeout 0" (create t ~sw ~idle_timeout:0.0);
  refused "max_age 0" (create t ~sw ~max_age:0.0);
  refused "acquire_timeout 0" (create t ~sw ~acquire_timeout:0.0);
  refused "acquire_timeout nan" (create t ~sw ~acquire_timeout:nan);
  let pool = create t ~sw (connect (server ())) in
  match Pool.use ~acquire_timeout:0.0 pool id with
  | (_ : (int, _) result) -> fail "a call without time was accepted"
  | exception Invalid_argument _ -> ()

let test_pp_error () =
  check string "timeout" "no connection came free in time" (show_error Pool.Timeout);
  check string "closed" "the connection pool is closed" (show_error Pool.Closed);
  check string "connect" "cannot open a connection: refused" (show_error (Pool.Connect "refused"))

(* {1 With real domains and sockets} *)

let stall_limit = 60.0

let test_two_domains_share_a_pool opens_in () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.mono_clock env in
  let domain_mgr =
    match opens_in with This_domain -> None | Own_domain -> Some (Eio.Stdenv.domain_mgr env)
  in
  Eio.Time.Timeout.run_exn (Eio.Time.Timeout.seconds clock stall_limit) @@ fun () ->
  let borrowers = 8 and rounds = 200 and max_size = 3 in
  let open_now = Atomic.make 0 and most = Atomic.make 0 in
  let shared_use = Atomic.make 0 and served = Atomic.make 0 in
  let connect ~sw : (bool Atomic.t, unit) result =
    (* One domain at a time calls [connect]. *)
    let now_open = 1 + Atomic.fetch_and_add open_now 1 in
    if now_open > Atomic.get most then Atomic.set most now_open;
    Eio.Switch.on_release sw (fun () -> Atomic.decr open_now);
    Ok (Atomic.make false)
  in
  Eio.Switch.run (fun sw ->
    let pool =
      Pool.create ~sw ~clock ?domain_mgr ~max_size ~acquire_timeout:stall_limit connect
    in
    let borrow round in_use =
      if Atomic.exchange in_use true then Atomic.incr shared_use;
      Eio.Fiber.yield ();
      Atomic.set in_use false;
      (* Now and then a borrower breaks its connection. *)
      if round mod 50 = 0 then raise Handler_bug
    in
    let domain () =
      Eio.Fiber.all
        (List.init borrowers (fun _ () ->
           for round = 1 to rounds do
             match Pool.use pool (borrow round) with
             | Ok () | (exception Handler_bug) -> Atomic.incr served
             | Error _ -> ()
           done))
    in
    let domains = Eio.Stdenv.domain_mgr env in
    Eio.Fiber.all
      [ (fun () -> Eio.Domain_manager.run domains domain);
        (fun () -> Eio.Domain_manager.run domains domain);
        domain ];
    check int "every call was served" (3 * borrowers * rounds) (Atomic.get served);
    check int "no connection had two borrowers" 0 (Atomic.get shared_use);
    check bool "never more than max_size" true (Atomic.get most <= max_size);
    check int "nothing stays lent" 0 (Pool.stats pool).lent);
  check int "everything is closed" 0 (Atomic.get open_now)

(* Stands for a C library that waits for a server: as long as it runs, nothing
   else runs in its domain. Returns whether [flag] was set, which does not
   happen when the fiber that sets it is held up as well. *)
let block_until flag =
  let give_up_at = Unix.gettimeofday () +. stall_limit in
  while not (Atomic.get flag) && Unix.gettimeofday () < give_up_at do Unix.sleepf 0.001 done;
  Atomic.get flag

let test_a_connect_that_blocks () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.mono_clock env and domain_mgr = Eio.Stdenv.domain_mgr env in
  let started = Atomic.make false and finish = Atomic.make false in
  let closed = Atomic.make false in
  Eio.Switch.run (fun sw ->
    let pool =
      Pool.create ~sw ~clock ~domain_mgr ~acquire_timeout:infinity (fun ~sw ->
        Eio.Switch.on_release sw (fun () -> Atomic.set closed true);
        Atomic.set started true;
        if block_until finish then Ok "connected" else Error "held up everybody")
    in
    let caller = Eio.Fiber.fork_promise ~sw (fun () -> Pool.use pool Fun.id) in
    (* This fiber runs while the connection is being opened. *)
    while not (Atomic.get started) do Eio.Fiber.yield () done;
    Atomic.set finish true;
    check (result string error) "the caller has it" (Ok "connected") (Eio.Promise.await_exn caller));
  check bool "the switch waited until it was closed" true (Atomic.get closed)

(* The callers may belong to another switch, which goes on. *)
let test_the_end_while_connect_blocks () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.mono_clock env and domain_mgr = Eio.Stdenv.domain_mgr env in
  let started = Atomic.make false and finish = Atomic.make false in
  let returned = Atomic.make false in
  Eio.Switch.run @@ fun outer ->
  let caller, set_caller = Eio.Promise.create () in
  Eio.Fiber.fork ~sw:outer (fun () ->
    Eio.Switch.run (fun sw ->
      let pool =
        Pool.create ~sw ~clock ~domain_mgr (fun ~sw:_ ->
          Atomic.set started true;
          ignore (block_until finish : bool);
          Atomic.set returned true;
          Error "too late")
      in
      Eio.Fiber.fork ~sw:outer (fun () ->
        Eio.Promise.resolve set_caller (Pool.use ~acquire_timeout:infinity pool id));
      while not (Atomic.get started) do Eio.Fiber.yield () done));
  check answer "the caller is told" (Error Pool.Closed) (Eio.Promise.await caller);
  check bool "before connect returns" false (Atomic.get returned);
  Atomic.set finish true

(* The example of pool.mli. *)
module Example = struct
  let connect_to net address ~sw =
    match Eio.Net.connect ~sw net address with
    | socket -> Ok socket
    | exception (Eio.Io _ as error) -> Error error

  let ask_upstream sockets question =
    Kirin.Pool.use sockets (fun socket ->
      Eio.Flow.copy_string (question ^ "\n") socket;
      Eio.Buf_read.(line (of_flow socket ~max_size:4096)))
end

let test_the_documented_example () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.mono_clock env and net = Eio.Stdenv.net env in
  Eio.Time.Timeout.run_exn (Eio.Time.Timeout.seconds clock stall_limit) @@ fun () ->
  Eio.Switch.run @@ fun server_sw ->
  let listener =
    Eio.Net.listen ~sw:server_sw ~backlog:5 net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  Eio.Fiber.fork_daemon ~sw:server_sw (fun () ->
    Eio.Net.run_server listener ~on_error:raise (fun flow _ ->
      let requests = Eio.Buf_read.of_flow flow ~max_size:4096 in
      while not (Eio.Buf_read.at_end_of_input requests) do
        Eio.Flow.copy_string ("echo " ^ Eio.Buf_read.line requests ^ "\n") flow
      done));
  Eio.Switch.run (fun sw ->
    let sockets =
      Kirin.Pool.create ~sw ~clock ~max_size:20
        (Example.connect_to net (Eio.Net.listening_addr listener))
    in
    List.iter
      (fun question ->
        match Example.ask_upstream sockets question with
        | Ok reply -> check string "reply" ("echo " ^ question) reply
        | Error error -> fail (Format.asprintf "%a" (Pool.pp_error Eio.Exn.pp) error))
      [ "one"; "two" ];
    check int "one socket served both" 1 (Pool.stats sockets).idle)

let () =
  let case name f = test_case name `Quick f in
  let both name f =
    [ case name (f This_domain); case (name ^ ", in a domain of its own") (f Own_domain) ]
  in
  Alcotest.run "Pool"
    [
      ( "lending",
        List.concat
          [
            both "opens on demand and reuses" test_opens_on_demand_and_reuses;
            both "never more than max_size" test_never_more_than_max_size;
            both "waiters are served in order" test_waiters_are_served_in_order;
          ] );
      ( "borrower does not finish",
        List.concat
          [
            both "cancelled: connection closed" test_cancelled_borrower_closes_the_connection;
            both "raised: connection closed" test_raising_borrower_closes_the_connection;
          ] );
      ( "waiting",
        List.concat
          [
            both "times out" test_waiting_times_out;
            both "cancelled waiter gives up its place" test_cancelled_waiter_gives_up_its_place;
            both "cancelled when it is served" (test_waiter_cancelled_when_it_is_served 30.0);
            both "cancelled when it is served, no time limit"
              (test_waiter_cancelled_when_it_is_served infinity);
            both "cancelled before" test_caller_that_was_cancelled_before;
          ] );
      ( "opening",
        List.concat
          [
            both "error reaches the caller" test_connect_error_reaches_the_caller;
            both "error reaches all who wait" test_connect_error_reaches_all_who_wait;
            both "how many at once" test_how_many_open_at_once;
            both "failed cleanup does not hide the error"
              test_failed_cleanup_does_not_hide_the_error;
            both "error that nobody waits for" test_error_that_nobody_waits_for;
            both "exception reaches the caller" test_connect_exception_reaches_the_caller;
            both "slow connect blocks nobody" test_slow_connect_blocks_nobody;
          ] );
      ( "upkeep",
        List.concat
          [
            both "min_size is opened at once and kept" test_min_size_is_opened_at_once_and_kept;
            both "min_size is retried" test_min_size_is_retried;
            both "idle connections are closed" test_idle_connections_are_closed;
            both "use postpones the idle timeout" test_use_postpones_the_idle_timeout;
            both "old connections are closed" test_old_connections_are_closed;
          ] );
      ( "broken connections",
        List.concat
          [
            both "check before lending" test_check_before_lending;
            both "one check for each caller" test_one_check_for_each_caller;
            both "a failed check keeps the place in line" test_failed_check_keeps_the_place_in_line;
            both "check that raises" test_check_that_raises;
            both "failed fiber of a connection" test_failed_fiber_of_a_connection;
          ] );
      ( "end of the switch",
        List.concat
          [
            both "waiting, later and lent" test_end_of_the_switch;
            both "a pool does not keep it open" test_pool_does_not_keep_the_switch_open;
            both "switch that fails" test_switch_that_fails;
            both "switch that was cancelled before" test_switch_that_was_cancelled;
          ] );
      ( "settings",
        case "pp_error" test_pp_error :: both "invalid ones are refused" test_invalid_settings );
      ( "real event loop",
        [
          case "two domains share a pool" (test_two_domains_share_a_pool This_domain);
          case "and a third one opens" (test_two_domains_share_a_pool Own_domain);
          case "a connect that blocks" test_a_connect_that_blocks;
          case "the end while connect blocks" test_the_end_while_connect_blocks;
          case "the documented example" test_the_documented_example;
        ] );
    ]
