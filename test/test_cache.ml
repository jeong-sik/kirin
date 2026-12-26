(** The cache in memory: values that are computed once for everybody. What one
    caller sees of size, order and time is in test_cache_qcheck.ml. *)

open Alcotest
module Cache = Kirin.Cache

let value = option string
let answer = result string string

(* -- Without a server ------------------------------------------------------------ *)

let test_before_the_server () =
  let cache = Cache.create () in
  check value "empty" None (Cache.get cache "a");
  Cache.set cache "a" "1";
  check value "set" (Some "1") (Cache.get cache "a");
  check string "computed" "2" (Cache.get_or_set cache "b" (fun () -> "2"));
  check string "kept" "2" (Cache.get_or_set cache "b" (fun () -> fail "computed again"));
  check bool "removed" true (Cache.remove cache "a");
  check bool "not there any more" false (Cache.remove cache "a");
  Cache.clear cache;
  check value "cleared" None (Cache.get cache "b");
  check_raises "what a computation raises" (Failure "no database") (fun () ->
    ignore (Cache.get_or_set cache "c" (fun () -> failwith "no database")))

let test_keys () =
  let cache = Cache.create () in
  let key id = "post", id, Some "ko" in
  Cache.set cache (key 7) "seven";
  check value "the same content" (Some "seven") (Cache.get cache (key 7));
  check value "another one" None (Cache.get cache (key 8))

(* [remove_if] looks at the entries in the order of the table, and that depends on
   the hash function. *)
let test_hash_function () =
  let order () =
    let cache = Cache.create () and seen = ref [] in
    for key = 1 to 100 do Cache.set cache key "value" done;
    Cache.remove_if cache (fun key _ -> seen := key :: !seen; false);
    !seen
  in
  check bool "the same in two caches" false (List.equal Int.equal (order ()) (order ()))

let test_default_size () = check int "1000" 1000 (Cache.stats (Cache.create ())).max_size

let test_refused_settings () =
  check_raises "size" (Invalid_argument "Cache.create: max_size is negative") (fun () ->
    ignore (Cache.create ~max_size:(-1) ()));
  (* Every comparison with NaN is false, so such an entry would never be too old. *)
  check_raises "default_ttl" (Invalid_argument "Cache.create: ttl is NaN") (fun () ->
    ignore (Cache.create ~default_ttl:nan ()));
  let cache = Cache.create () in
  check_raises "set" (Invalid_argument "Cache.set: ttl is NaN") (fun () ->
    Cache.set ~ttl:nan cache "a" "1");
  check_raises "get_or_set" (Invalid_argument "Cache.get_or_set: ttl is NaN") (fun () ->
    ignore (Cache.get_or_set ~ttl:nan cache "a" (fun () -> fail "computed")));
  check int "nothing was kept" 0 (Cache.stats cache).current_size;
  check_raises "get_or_set_result" (Invalid_argument "Cache.get_or_set_result: ttl is NaN")
    (fun () ->
      ignore
        (Cache.get_or_set_result ~ttl:nan (Cache.create ()) "a" (fun () -> fail "computed")
         : (string, string) result))

let test_no_room () =
  let cache = Cache.create ~max_size:0 () in
  Cache.set cache "a" "1";
  check value "not kept" None (Cache.get cache "a");
  check string "computed" "2" (Cache.get_or_set cache "a" (fun () -> "2"));
  check value "not kept either" None (Cache.get cache "a")

(* The functions of a database return their errors. When it is there again, the next request must
   get its answer, and not the error out of the memory. *)
let test_only_ok_is_kept () =
  let cache = Cache.create () in
  let asks what expected compute =
    check answer what expected (Cache.get_or_set_result cache "k" compute)
  in
  asks "away" (Error "no database") (fun () -> Error "no database");
  check (option answer) "nothing is kept" None (Cache.get cache "k");
  asks "there again" (Ok "value") (fun () -> Ok "value");
  asks "kept" (Ok "value") (fun () -> fail "computed again");
  let everything = Cache.create () in
  let first = Cache.get_or_set everything "k" (fun () -> Error "no database") in
  check answer "get_or_set keeps an error too" first
    (Cache.get_or_set everything "k" (fun () -> fail "computed again"))

(* -- Time ------------------------------------------------------------------------- *)

let test_time_of_a_computation () =
  let time = ref 100. in
  let cache = Cache.create ~clock:(Hand_clock.make time) () in
  let slow () =
    time := !time +. 10.;
    "1"
  in
  check string "computed" "1" (Cache.get_or_set ~ttl:5. cache "a" slow);
  time := !time +. 4.5;
  check value "counted from its end" (Some "1") (Cache.get cache "a");
  time := !time +. 0.5;
  check value "too old" None (Cache.get cache "a");
  let results = Cache.create ~clock:(Hand_clock.make time) () in
  let ask answer = Cache.get_or_set_result ~ttl:5. results "a" (fun () -> Ok answer) in
  check answer "computed" (Ok "1") (ask "1");
  time := !time +. 4.5;
  check answer "still good" (Ok "1") (ask "2");
  time := !time +. 0.5;
  check answer "too old" (Ok "3") (ask "3")

let test_no_time_to_live () =
  let time = ref 0. in
  let cache = Cache.create ~clock:(Hand_clock.make time) () in
  Cache.set cache "a" "1";
  let ten_years = 10. *. 365. *. 86_400. in
  time := ten_years;
  check value "still there" (Some "1") (Cache.get cache "a")

(* -- One computation for all ---------------------------------------------------------- *)

(* The mock loop raises [Deadlock_detected] when somebody waits for ever. *)
let in_eio test () = Eio_mock.Backend.run test

(* The results of [callers] fibers that ask for the same key, and how often one of
   them computed. *)
let ask_together ~callers cache compute =
  let runs = ref 0 in
  let ask _ =
    match
      Cache.get_or_set cache "k" (fun () ->
        incr runs;
        Eio.Fiber.yield ();
        compute ())
    with
    | result -> Ok result
    | exception Failure message -> Error message
  in
  let results = Eio.Fiber.List.map ask (List.init callers Fun.id) in
  results, !runs

let test_together () =
  let cache = Cache.create () in
  let results, runs = ask_together ~callers:10 cache (fun () -> "value") in
  check (list (result string string)) "for all" (List.init 10 (fun _ -> Ok "value")) results;
  check int "computed once" 1 runs;
  check value "kept" (Some "value") (Cache.get cache "k")

let test_failure () =
  let cache = Cache.create () in
  let results, runs = ask_together ~callers:10 cache (fun () -> failwith "no database") in
  check (list (result string string)) "for all"
    (List.init 10 (fun _ -> Error "no database"))
    results;
  check int "tried once" 1 runs;
  check value "nothing is kept" None (Cache.get cache "k");
  check string "the next one tries again" "value" (Cache.get_or_set cache "k" (fun () -> "value"))

let test_error_together () =
  let cache = Cache.create () and runs = ref 0 in
  let ask _ =
    Cache.get_or_set_result cache "k" (fun () ->
      incr runs;
      Eio.Fiber.yield ();
      Error "no database")
  in
  let results = Eio.Fiber.List.map ask (List.init 10 Fun.id) in
  check (list answer) "for all" (List.init 10 (fun _ -> Error "no database")) results;
  check int "tried once" 1 !runs;
  check answer "the next one tries again" (Ok "value")
    (Cache.get_or_set_result cache "k" (fun () -> Ok "value"))

(* The request of the one who computes ends, while [others] wait. [leaving] is its
   computation. *)
let leave_while_others_wait ~leaving others =
  let cache = Cache.create () in
  let leave, set_leave = Eio.Promise.create () in
  let runs = ref [] in
  Eio.Switch.run @@ fun sw ->
  Eio.Fiber.fork ~sw (fun () ->
    Eio.Fiber.first
      (fun () -> try ignore (Cache.get_or_set cache "k" leaving) with Failure _ -> ())
      (fun () -> Eio.Promise.await leave));
  let ask name =
    Eio.Fiber.fork_promise ~sw (fun () ->
      Cache.get_or_set cache "k" (fun () ->
        runs := name :: !runs;
        Eio.Fiber.yield ();
        name))
  in
  let answers = List.map ask others in
  check (list string) "they wait" [] !runs;
  Eio.Promise.resolve set_leave ();
  let results = List.map Eio.Promise.await_exn answers in
  match !runs with
  | [ name ] -> check (list string) "one of them computes" (List.map (fun _ -> name) others) results
  | runs -> failf "%d computations" (List.length runs)

let test_leaving () = leave_while_others_wait ~leaving:Eio.Fiber.await_cancel [ "a"; "b"; "c" ]

(* The exception comes from the end of the request, whatever it says. *)
let test_leaving_with_another_exception () =
  leave_while_others_wait [ "a"; "b"; "c" ] ~leaving:(fun () ->
    try Eio.Fiber.await_cancel () with Eio.Cancel.Cancelled _ -> failwith "the query was stopped")

let test_leaving_alone () =
  let cache = Cache.create () in
  Eio.Fiber.first
    (fun () -> ignore (Cache.get_or_set cache "k" Eio.Fiber.await_cancel))
    (fun () -> ());
  check string "the next one computes" "value" (Cache.get_or_set cache "k" (fun () -> "value"))

(* A job that the computation needed was stopped, and not this request. The others
   are not stopped either, so they must not get this exception. *)
let test_cancelled_elsewhere () =
  let cache = Cache.create () in
  let stop, set_stop = Eio.Promise.create () in
  Eio.Switch.run @@ fun sw ->
  let ask compute = Eio.Fiber.fork_promise ~sw (fun () -> Cache.get_or_set cache "k" compute) in
  let first =
    ask (fun () ->
      Eio.Promise.await stop;
      raise (Eio.Cancel.Cancelled (Failure "the job was stopped")))
  in
  let second = ask (fun () -> "value") in
  Eio.Promise.resolve set_stop ();
  check bool "for the one who computes" true (Result.is_error (Eio.Promise.await first));
  check string "the next one computes" "value" (Eio.Promise.await_exn second)

let test_waiting_one_leaves () =
  let cache = Cache.create () in
  let finish, set_finish = Eio.Promise.create () in
  Eio.Switch.run @@ fun sw ->
  let first =
    Eio.Fiber.fork_promise ~sw (fun () ->
      Cache.get_or_set cache "k" (fun () -> Eio.Promise.await finish; "value"))
  in
  Eio.Fiber.first
    (fun () -> ignore (Cache.get_or_set cache "k" (fun () -> fail "computed twice")))
    (fun () -> ());
  Eio.Promise.resolve set_finish ();
  check string "the others do not notice" "value" (Eio.Promise.await_exn first);
  check value "kept" (Some "value") (Cache.get cache "k")

(* -- Changes during a computation --------------------------------------------------------- *)

(* What somebody gets who asked before [change], who asks after it, and what is
   kept. The first computation has read the old state. *)
let around change =
  let cache = Cache.create () in
  let finish, set_finish = Eio.Promise.create () in
  Eio.Switch.run @@ fun sw ->
  let ask compute = Eio.Fiber.fork_promise ~sw (fun () -> Cache.get_or_set cache "k" compute) in
  let before = ask (fun () -> Eio.Promise.await finish; "old") in
  change cache;
  let after = ask (fun () -> "new") in
  Eio.Promise.resolve set_finish ();
  let before = Eio.Promise.await_exn before in
  before, Eio.Promise.await_exn after, Cache.get cache "k"

let test_changes () =
  let is what expected change = check (triple string string value) what expected (around change) in
  is "no change" ("old", "old", Some "old") ignore;
  is "remove" ("old", "new", Some "new") (fun cache -> ignore (Cache.remove cache "k"));
  is "remove_if" ("old", "new", Some "new") (fun cache -> Cache.remove_if cache (fun _ _ -> false));
  is "clear" ("old", "new", Some "new") Cache.clear;
  is "set" ("old", "set", Some "set") (fun cache -> Cache.set cache "k" "set");
  is "another key" ("old", "old", Some "old") (fun cache -> ignore (Cache.remove cache "other"))

(* The old computation ends while the new one runs. *)
let test_two_computations () =
  let cache = Cache.create () in
  let old_state, end_old = Eio.Promise.create () and new_state, end_new = Eio.Promise.create () in
  Eio.Switch.run @@ fun sw ->
  let ask compute = Eio.Fiber.fork_promise ~sw (fun () -> Cache.get_or_set cache "k" compute) in
  let before = ask (fun () -> Eio.Promise.await old_state) in
  ignore (Cache.remove cache "k");
  let after = ask (fun () -> Eio.Promise.await new_state) in
  Eio.Promise.resolve end_old "old";
  check string "for who asked before" "old" (Eio.Promise.await_exn before);
  check value "not kept" None (Cache.get cache "k");
  let later = ask (fun () -> fail "computed a third time") in
  Eio.Promise.resolve end_new "new";
  check string "for who asked after" "new" (Eio.Promise.await_exn after);
  check string "and later" "new" (Eio.Promise.await_exn later);
  check value "kept" (Some "new") (Cache.get cache "k")

let test_remove_if () =
  let cache = Cache.create () in
  List.iter (fun key -> Cache.set cache key (key * 10)) [ 1; 2; 3; 4 ];
  (* It can use the cache, also change it. *)
  Cache.remove_if cache (fun key value ->
    if key = 4 then Cache.set cache 4 1000;
    ignore (Cache.get cache key);
    value >= 30);
  check (list (option int)) "chosen by key and value, but not what is new"
    [ Some 10; Some 20; None; Some 1000 ]
    (List.map (Cache.get cache) [ 1; 2; 3; 4 ])

let test_computation_uses_the_cache () =
  let cache = Cache.create () in
  let page =
    Cache.get_or_set cache "page" (fun () ->
      "page for " ^ Cache.get_or_set cache "user" (fun () -> "Mina"))
  in
  check string "another key" "page for Mina" page

(* -- Domains ------------------------------------------------------------------------------------ *)

(* Computes when all [callers] have found out that there is no value. *)
let compute_when_all_miss ~callers cache runs () =
  Atomic.incr runs;
  while (Cache.stats cache).misses < callers do Domain.cpu_relax () done;
  "value"

let test_together_in_domains () =
  let callers = 4 in
  let cache = Cache.create () and runs = Atomic.make 0 in
  let compute = compute_when_all_miss ~callers cache runs in
  Eio_main.run @@ fun env ->
  let results =
    Eio.Fiber.List.map
      (fun _ ->
        Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) (fun () ->
          Cache.get_or_set cache "k" compute))
      (List.init callers Fun.id)
  in
  check (list string) "for all" (List.init callers (fun _ -> "value")) results;
  check int "computed once" 1 (Atomic.get runs)

(* Also when the second one asks just as the first one is done. *)
let test_close_behind () =
  let callers = 2 and keys = 1000 in
  let cache = Cache.create ~max_size:keys () and runs = Atomic.make 0 in
  let ready = Array.init keys (fun _ -> Atomic.make 0) in
  let ask_for_all seed () =
    let state = Random.State.make [| seed |] in
    for key = 0 to keys - 1 do
      Atomic.incr ready.(key);
      while Atomic.get ready.(key) < callers do Domain.cpu_relax () done;
      for _ = 1 to Random.State.int state 100 do Domain.cpu_relax () done;
      Cache.get_or_set cache key (fun () -> Atomic.incr runs)
    done
  in
  Eio_main.run @@ fun env ->
  Eio.Fiber.List.iter
    (fun seed -> Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) (ask_for_all seed))
    (List.init callers Fun.id);
  check int "each key once" keys (Atomic.get runs)

(* Nobody can wait there, so the second one computes for itself. *)
let test_domains_without_eio () =
  let cache = Cache.create () and second = ref "" in
  let ask_elsewhere () =
    Domain.join (Domain.spawn (fun () -> Cache.get_or_set cache "k" (fun () -> "second")))
  in
  let first = Cache.get_or_set cache "k" (fun () -> second := ask_elsewhere (); "first") in
  check (pair string string) "each has its own" ("first", "second") (first, !second);
  check value "kept" (Some "first") (Cache.get cache "k")

let test_at_the_same_time () =
  let size = 10 and rounds = 20_000 in
  let cache = Cache.create ~max_size:size () in
  let asked = Atomic.make 0 and wrong = Atomic.make 0 in
  let work seed () =
    let state = Random.State.make [| seed |] in
    for _ = 1 to rounds do
      let key = Random.State.int state (2 * size) in
      match Random.State.int state 4 with
      | 0 -> Cache.set cache key key
      | 1 -> ignore (Cache.remove cache key)
      | _ ->
        Atomic.incr asked;
        if Cache.get_or_set cache key (fun () -> key) <> key then Atomic.incr wrong
    done
  in
  List.iter Domain.join (List.init 4 (fun seed -> Domain.spawn (work seed)));
  check int "values of other keys" 0 (Atomic.get wrong);
  let { Cache.current_size; hits; misses; _ } = Cache.stats cache in
  check int "each question counts" (Atomic.get asked) (hits + misses);
  let found keys = List.filter_map (Cache.get cache) keys in
  check int "each entry can be found" current_size
    (List.length (found (List.init (2 * size) Fun.id)));
  let new_keys = List.init (3 * size) (fun i -> 1000 + i) in
  List.iter (fun key -> Cache.set cache key key) new_keys;
  check (list int) "the last ones stay"
    (List.filteri (fun i _ -> i >= 2 * size) new_keys)
    (found (List.init (2 * size) Fun.id @ new_keys))

let () =
  let case name test = test_case name `Quick test in
  run "Cache"
    [
      ( "basics",
        [
          case "before the server starts" test_before_the_server;
          case "keys" test_keys;
          case "keys that a client chooses" test_hash_function;
          case "default size" test_default_size;
          case "refused settings" test_refused_settings;
          case "no room" test_no_room;
          case "only what has worked" test_only_ok_is_kept;
          case "the time of a computation" test_time_of_a_computation;
          case "without a time to live" test_no_time_to_live;
        ] );
      ( "together",
        [
          case "one computes" (in_eio test_together);
          case "a failure is for all" (in_eio test_failure);
          case "an error is for all" (in_eio test_error_together);
          case "who computes leaves" (in_eio test_leaving);
          case "and raises something else" (in_eio test_leaving_with_another_exception);
          case "who computes leaves, and nobody waits" (in_eio test_leaving_alone);
          case "something else is cancelled" (in_eio test_cancelled_elsewhere);
          case "who waits leaves" (in_eio test_waiting_one_leaves);
        ] );
      ( "changes",
        [
          case "during a computation" (in_eio test_changes);
          case "two computations" (in_eio test_two_computations);
          case "remove_if" test_remove_if;
          case "a computation that uses the cache" (in_eio test_computation_uses_the_cache);
        ] );
      ( "domains",
        [
          case "one computes" test_together_in_domains;
          case "close behind each other" test_close_behind;
          case "without Eio" test_domains_without_eio;
          case "at the same time" test_at_the_same_time;
        ] );
    ]
