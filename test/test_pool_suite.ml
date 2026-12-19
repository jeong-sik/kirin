(** Connection Pool tests (Phase 9) *)

open Alcotest
open Test_helpers

let test_pool_create () =
  let counter = ref 0 in
  let pool = Kirin.Pool.create
    ~min_size:1
    ~max_size:5
    ~create:(fun () -> incr counter; !counter)
    ~destroy:(fun _ -> ())
    ()
  in
  check int "initial in_use" 0 (Kirin.Pool.active_count pool);
  check bool "has available" true (Kirin.Pool.has_available pool)

let test_pool_acquire_release () =
  let pool = Kirin.Pool.create
    ~max_size:3
    ~create:(fun () -> "connection")
    ~destroy:(fun _ -> ())
    ()
  in
  let conn = Kirin.Pool.acquire pool in
  check string "got connection" "connection" conn.Kirin.Pool.conn;
  check int "active count" 1 (Kirin.Pool.active_count pool);
  Kirin.Pool.release pool conn;
  check int "after release" 0 (Kirin.Pool.active_count pool);
  check int "idle count" 1 (Kirin.Pool.idle_count pool)

let test_pool_use () =
  let pool = Kirin.Pool.create
    ~max_size:2
    ~create:(fun () -> 42)
    ~destroy:(fun _ -> ())
    ()
  in
  let result = Kirin.Pool.use pool (fun conn -> conn * 2) in
  check int "use result" 84 result;
  check int "released" 0 (Kirin.Pool.active_count pool)

let test_pool_stats () =
  let pool = Kirin.Pool.create
    ~max_size:5
    ~create:(fun () -> ())
    ~destroy:(fun _ -> ())
    ()
  in
  let _ = Kirin.Pool.use pool (fun _ -> ()) in
  let _ = Kirin.Pool.use pool (fun _ -> ()) in
  let stats = Kirin.Pool.stats pool in
  check int "total acquisitions" 2 stats.total_acquisitions

let test_pool_validate () =
  let valid = ref true in
  let pool = Kirin.Pool.create
    ~max_size:2
    ~create:(fun () -> "conn")
    ~destroy:(fun _ -> ())
    ~validate:(fun _ -> !valid)
    ()
  in
  (* First acquire creates connection *)
  let _ = Kirin.Pool.use pool (fun _ -> ()) in
  check int "idle after use" 1 (Kirin.Pool.idle_count pool);
  (* Invalidate connections *)
  valid := false;
  let removed = Kirin.Pool.validate_all pool in
  check int "removed invalid" 1 removed;
  check int "idle after validate" 0 (Kirin.Pool.idle_count pool)

let test_pool_shutdown () =
  let destroyed = ref 0 in
  let pool = Kirin.Pool.create
    ~max_size:3
    ~create:(fun () -> "conn")
    ~destroy:(fun _ -> incr destroyed)
    ()
  in
  (* Create some connections *)
  let _ = Kirin.Pool.use pool (fun _ -> ()) in
  let _ = Kirin.Pool.use pool (fun _ -> ()) in
  Kirin.Pool.shutdown pool;
  check int "idle after shutdown" 0 (Kirin.Pool.idle_count pool)

let test_pool_error_to_string () =
  check string "timeout error" "Connection pool timeout"
    (Kirin.Pool.error_to_string Kirin.Pool.Timeout);
  check string "exhausted error" "Connection pool exhausted"
    (Kirin.Pool.error_to_string Kirin.Pool.Pool_exhausted)

(* Before this PR, [acquire]'s wait loop used [Eio.Condition.await]
   inside an elapsed-time guard.  [await] has no deadline parameter,
   so if every in-use connection hung (slow downstream / deadlocked
   handler / dropped socket) [release] never broadcast and the wait
   blocked forever — the configured [max_wait_time] was silently
   dead.  Pin the new contract: [acquire] raises [Pool_error Timeout]
   within approximately [max_wait_time] seconds even when no
   connection is ever released. *)

let test_acquire_honours_max_wait_time_when_all_connections_hang () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  Kirin.Time_compat.set_clock clock;
  Fun.protect
    ~finally:(fun () -> Kirin.Time_compat.clear_clock ())
    (fun () ->
      let pool = Kirin.Pool.create
        ~min_size:0
        ~max_size:1
        ~max_wait_time:0.15
        ~create:(fun () -> "conn")
        ~destroy:(fun _ -> ())
        ()
      in
      (* Take the only slot and never release it. *)
      let _held = Kirin.Pool.acquire pool in
      let t0 = Unix.gettimeofday () in
      let raised =
        try
          let _ = Kirin.Pool.acquire pool in
          `Got_connection
        with Kirin.Pool.Pool_error Kirin.Pool.Timeout -> `Timed_out
      in
      let elapsed = Unix.gettimeofday () -. t0 in
      check bool "second acquire raised Timeout"
        true
        (raised = `Timed_out);
      check bool
        (Printf.sprintf "elapsed %.3fs ∈ [0.15, 1.0]" elapsed)
        true
        (elapsed >= 0.15 && elapsed < 1.0);
      let s = Kirin.Pool.stats pool in
      check int "timeout counted in stats" 1 s.total_timeouts)

let test_acquire_succeeds_quickly_when_connection_released () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  Kirin.Time_compat.set_clock clock;
  Fun.protect
    ~finally:(fun () -> Kirin.Time_compat.clear_clock ())
    (fun () ->
      Eio.Switch.run @@ fun sw ->
      let pool = Kirin.Pool.create
        ~min_size:0
        ~max_size:1
        ~max_wait_time:5.0
        ~create:(fun () -> "conn")
        ~destroy:(fun _ -> ())
        ()
      in
      let first = Kirin.Pool.acquire pool in
      Eio.Fiber.fork ~sw (fun () ->
        Eio.Time.sleep clock 0.05;
        Kirin.Pool.release pool first);
      let t0 = Unix.gettimeofday () in
      let _ = Kirin.Pool.acquire pool in
      let elapsed = Unix.gettimeofday () -. t0 in
      (* Returned well before the 5s timeout. *)
      check bool
        (Printf.sprintf "acquired in %.3fs (< 1s)" elapsed)
        true
        (elapsed < 1.0))

(* Install [clock] as the [Time_compat] clock for [f], then put the env clock
   back, because other tests in this executable expect one to be set. *)
let with_global_clock env clock f =
  Kirin.Time_compat.set_clock clock;
  Fun.protect
    ~finally:(fun () -> Kirin.Time_compat.set_clock (Eio.Stdenv.clock env))
    f

(* The old code waited inside [Eio.Mutex.use_rw ~protect:true], which no
   timeout can cancel.  So the tests that used to stall check the order in
   which fibers got through instead of a deadline: on the old code a second
   fiber unblocks the first one, and the order comes out wrong. *)

(* A user [create] that raises used to run inside [Eio.Mutex.use_rw], which
   disables the mutex: every later pool call raised [Eio.Mutex.Poisoned]. *)
let test_acquire_after_failed_create () =
  Eio_main.run @@ fun _env ->
  let attempts = ref 0 in
  let pool = Kirin.Pool.create
    ~max_size:1
    ~create:(fun () ->
      incr attempts;
      if !attempts = 1 then failwith "connect refused" else "conn")
    ~destroy:(fun _ -> ())
    ()
  in
  check_raises "first create fails" (Failure "connect refused")
    (fun () -> ignore (Kirin.Pool.acquire pool));
  check int "failed create gives its slot back" 0 (Kirin.Pool.active_count pool);
  let pooled = Kirin.Pool.acquire pool in
  check string "second acquire gets a connection" "conn" pooled.Kirin.Pool.conn;
  check int "create failure counted" 1 (Kirin.Pool.stats pool).total_errors;
  Kirin.Pool.release pool pooled

(* An expired idle connection at the head of the list used to be destroyed,
   and then [acquire] waited for some other fiber's [release] even though
   the pool had room for a new connection. *)
let test_expired_idle_head_is_replaced () =
  Eio_main.run @@ fun env ->
  let clock = Eio_mock.Clock.make () in
  with_global_clock env (clock :> float Eio.Time.clock_ty Eio.Resource.t) @@ fun () ->
  let next_id = ref 0 in
  let destroyed = ref [] in
  let pool = Kirin.Pool.create
    ~max_size:2
    ~idle_timeout:10.0
    ~create:(fun () -> incr next_id; !next_id)
    ~destroy:(fun conn -> destroyed := conn :: !destroyed)
    ()
  in
  let held = Kirin.Pool.acquire pool in
  Kirin.Pool.release pool (Kirin.Pool.acquire pool);
  Eio_mock.Clock.set_time clock 11.0;
  (* Connection 1 is held, connection 2 sits idle and has expired. *)
  let events = ref [] in
  Eio.Fiber.both
    (fun () ->
      let pooled = Kirin.Pool.acquire pool in
      events := `Acquired pooled.Kirin.Pool.conn :: !events;
      Kirin.Pool.release pool pooled)
    (fun () ->
      events := `Released_held :: !events;
      Kirin.Pool.release pool held);
  check (list int) "expired connection destroyed" [2] !destroyed;
  check bool "acquire created connection 3 without waiting" true
    (List.rev !events = [`Acquired 3; `Released_held])

(* [create] used to run with the pool mutex held, so a slow connect blocked
   every other pool call, [stats] included. *)
let test_slow_create_does_not_hold_the_lock () =
  Eio_main.run @@ fun _env ->
  let connected, connect = Eio.Promise.create () in
  let pool = Kirin.Pool.create
    ~max_size:2
    ~create:(fun () -> Eio.Promise.await connected; "conn")
    ~destroy:(fun _ -> ())
    ()
  in
  let events = ref [] in
  Eio.Fiber.all [
    (fun () -> Kirin.Pool.release pool (Kirin.Pool.acquire pool));
    (* Runs while the first fiber is suspended inside [create]. *)
    (fun () ->
      let active = Kirin.Pool.active_count pool in
      events := `Read_active active :: !events);
    (fun () ->
      events := `Connected :: !events;
      Eio.Promise.resolve connect ());
  ];
  check bool "stats read while connecting, slot already reserved" true
    (List.rev !events = [`Read_active 1; `Connected]);
  check int "connection returned" 1 (Kirin.Pool.idle_count pool)

(* A user [destroy] that raises used to poison the mutex the same way. *)
let test_failing_destroy_does_not_poison () =
  Eio_main.run @@ fun _env ->
  let pool = Kirin.Pool.create
    ~max_size:1
    ~create:(fun () -> "conn")
    ~destroy:(fun _ -> failwith "close failed")
    ~validate:(fun _ -> false)
    ()
  in
  (* [validate] says no, so [release] destroys the connection. *)
  Kirin.Pool.release pool (Kirin.Pool.acquire pool);
  check int "slot given back" 0 (Kirin.Pool.active_count pool);
  check int "destroy failure counted" 1 (Kirin.Pool.stats pool).total_errors;
  let pooled = Kirin.Pool.acquire pool in
  check string "pool still usable" "conn" pooled.Kirin.Pool.conn

let tests = [
  test_case "pool create" `Quick (with_eio test_pool_create);
  test_case "acquire release" `Quick (with_eio test_pool_acquire_release);
  test_case "pool use" `Quick (with_eio test_pool_use);
  test_case "pool stats" `Quick (with_eio test_pool_stats);
  test_case "pool validate" `Quick (with_eio test_pool_validate);
  test_case "pool shutdown" `Quick (with_eio test_pool_shutdown);
  test_case "error to string" `Quick (with_eio test_pool_error_to_string);
  test_case "acquire honours max_wait_time when connections hang" `Quick test_acquire_honours_max_wait_time_when_all_connections_hang;
  test_case "acquire succeeds quickly when released" `Quick test_acquire_succeeds_quickly_when_connection_released;
  test_case "acquire after a failed create" `Quick test_acquire_after_failed_create;
  test_case "expired idle head is replaced" `Quick test_expired_idle_head_is_replaced;
  test_case "slow create does not hold the lock" `Quick test_slow_create_does_not_hold_the_lock;
  test_case "failing destroy does not poison" `Quick test_failing_destroy_does_not_poison;
]
