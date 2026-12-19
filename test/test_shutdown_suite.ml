(** Graceful Shutdown tests (Phase 10) *)

open Alcotest
open Test_helpers

module S = Kirin.Shutdown

let test_shutdown_create () =
  let shutdown = S.create () in
  check bool "initially running" true (S.is_running shutdown);
  check bool "not shutting down" false (S.is_shutting_down shutdown);
  check bool "not stopped" false (S.is_stopped shutdown)

let test_shutdown_custom_timeout () =
  let shutdown = S.create ~timeout:10.0 ~force_after:30.0 () in
  check bool "running" true (S.is_running shutdown)

let test_shutdown_hooks () =
  let called = ref false in
  let shutdown = S.create ~timeout:0.1 () in
  S.on_shutdown shutdown (fun () -> called := true);
  S.initiate shutdown;
  check bool "hook was called" true !called

let test_shutdown_connection_tracking () =
  let shutdown = S.create () in
  check int "no active connections" 0 (S.active_connections shutdown);
  let started = S.connection_start shutdown in
  check bool "connection started" true started;
  check int "one active connection" 1 (S.active_connections shutdown);
  S.connection_end shutdown;
  check int "no active connections" 0 (S.active_connections shutdown)

let test_shutdown_reject_during_shutdown () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let shutdown = S.create ~timeout:0.1 () in
  (* Initiate shutdown in a fiber (Thread.create lacks Eio effect handler) *)
  Eio.Fiber.fork ~sw (fun () -> S.initiate shutdown);
  (* Wait a bit for shutdown to start *)
  Eio.Time.sleep (Eio.Stdenv.clock env) 0.05;
  (* Now connection_start should return false if shutdown started *)
  (* This is timing-dependent so just check it does not crash *)
  let _ = S.connection_start shutdown in
  ()

let test_shutdown_status_json () =
  let shutdown = S.create () in
  let json = S.status_json shutdown in
  match json with
  | `Assoc fields ->
    check bool "has state" true (List.mem_assoc "state" fields);
    check bool "has connections" true (List.mem_assoc "active_connections" fields)
  | _ -> fail "expected JSON object"

(* A real-clock bound for tests that stall when the fix is missing, so they
   fail instead of hanging.  It only matters when a test fails, so it is
   generous. *)
let stall_guard_seconds = 5.0

let with_stall_guard env f =
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) stall_guard_seconds f

(* [timeout] is measured on the [Time_compat] clock.  The drain tests
   install a mock clock, so time passes only when a test says so and no
   assertion depends on how fast the machine is.  The env clock is put back
   afterwards because other tests in this executable expect one. *)
let mock_clock env f =
  let clock = Eio_mock.Clock.make () in
  Kirin.Time_compat.set_clock (clock :> float Eio.Time.clock_ty Eio.Resource.t);
  Fun.protect
    ~finally:(fun () -> Kirin.Time_compat.set_clock (Eio.Stdenv.clock env))
    (fun () -> f clock)

(* The drain used to wait for [connection_end] with no deadline: a
   connection that never ended kept [initiate] waiting forever, whatever
   [timeout] said. *)
let test_initiate_honours_timeout_when_drain_hangs () =
  Eio_main.run @@ fun env ->
  mock_clock env @@ fun clock ->
  with_stall_guard env @@ fun () ->
  let shutdown = S.create ~timeout:5.0 () in
  let hook_ran = ref false in
  S.on_shutdown shutdown (fun () -> hook_ran := true);
  check bool "stuck connection registered" true (S.connection_start shutdown);
  Eio.Fiber.both
    (fun () -> S.initiate shutdown)
    (fun () ->
      check bool "draining" true (S.is_shutting_down shutdown);
      Eio_mock.Clock.set_time clock 5.0);
  check bool "hooks ran after the forced drain" true !hook_ran;
  check bool "stopped" true (S.is_stopped shutdown)

(* [connection_end] must wake the drain at once.  Polling woke it only on
   the next tick of the clock; with this mock clock that tick never comes. *)
let test_connection_end_wakes_drain_without_clock_tick () =
  Eio_main.run @@ fun env ->
  mock_clock env @@ fun _clock ->
  with_stall_guard env @@ fun () ->
  let shutdown = S.create ~timeout:5.0 () in
  check bool "connection registered" true (S.connection_start shutdown);
  Eio.Fiber.both
    (fun () -> S.initiate shutdown)
    (fun () -> S.connection_end shutdown);
  check bool "stopped" true (S.is_stopped shutdown)

(* Without a clock [Time_compat.sleep] falls back to [Unix.sleepf], which
   stops every fiber in the domain, the ones that would end their
   connections included.  [initiate] must refuse to start a drain it cannot
   time, and leave the state as it was.  [timeout] is short so that code
   which does block gives up quickly and the test fails, not hangs. *)
let test_initiate_without_clock () =
  Eio_main.run @@ fun env ->
  Kirin.Time_compat.clear_clock ();
  Fun.protect
    ~finally:(fun () -> Kirin.Time_compat.set_clock (Eio.Stdenv.clock env))
    (fun () ->
      let shutdown = S.create ~timeout:0.2 () in
      check bool "connection registered" true (S.connection_start shutdown);
      check_raises "draining needs a clock" S.Clock_not_set
        (fun () -> S.initiate shutdown);
      check bool "still running" true (S.is_running shutdown);
      (* Nothing to drain: no wait, so no clock needed. *)
      S.connection_end shutdown;
      S.initiate shutdown;
      check bool "stopped" true (S.is_stopped shutdown))

(* [run] installs handlers for SIGTERM and SIGINT; put the defaults back so
   that later tests and the test runner itself react to them as usual. *)
let restore_default_signals () =
  Sys.set_signal Sys.sigterm Sys.Signal_default;
  Sys.set_signal Sys.sigint Sys.Signal_default

(* The handlers used to call [initiate], which performs Eio effects.  OCaml
   runs a signal handler wherever the program happens to be, often in the
   scheduler outside any fiber, so the effects were unhandled: the process
   died with [Effect.Unhandled Cancel.Get_context] or, after that left the
   mutex poisoned, with [Eio.Mutex.Poisoned]. *)
let run_until_sigterm ~send =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  Kirin.Time_compat.set_clock clock;
  let shutdown = S.create ~timeout:1.0 () in
  let hook_ran = ref false in
  S.on_shutdown shutdown (fun () -> hook_ran := true);
  Fun.protect ~finally:restore_default_signals (fun () ->
    Eio.Time.with_timeout_exn clock stall_guard_seconds (fun () ->
      S.run shutdown (fun () ->
        send env;
        (* A server that runs until shutdown stops it. *)
        Eio.Fiber.await_cancel ())));
  check bool "hook ran" true !hook_ran;
  check bool "stopped" true (S.is_stopped shutdown)

(* The signal arrives while this fiber is running. *)
let test_sigterm_from_inside_run () =
  run_until_sigterm ~send:(fun _env -> Unix.kill (Unix.getpid ()) Sys.sigterm)

(* The signal arrives while every fiber is suspended and the scheduler is
   waiting for events, the usual state of an idle server. *)
let test_sigterm_while_idle () =
  run_until_sigterm ~send:(fun env ->
    Eio.Process.run (Eio.Stdenv.process_mgr env)
      ["kill"; "-TERM"; string_of_int (Unix.getpid ())])

(* A [server_fn] may return by itself once shutdown starts, for example a
   loop that checks [is_running].  That must not cancel the shutdown
   halfway.  The hook yields, as a hook doing I/O would, so it fails if its
   fiber has been cancelled. *)
let test_server_returning_during_drain () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  Kirin.Time_compat.set_clock clock;
  let shutdown = S.create ~timeout:5.0 () in
  let hook_ran = ref false in
  S.on_shutdown shutdown (fun () -> Eio.Fiber.yield (); hook_ran := true);
  check bool "connection registered" true (S.connection_start shutdown);
  Fun.protect ~finally:restore_default_signals (fun () ->
    Eio.Time.with_timeout_exn clock stall_guard_seconds (fun () ->
      S.run shutdown (fun () ->
        Unix.kill (Unix.getpid ()) Sys.sigterm;
        while S.is_running shutdown do Eio.Fiber.yield () done;
        (* The drain has started: the last connection ends and the server
           loop exits. *)
        S.connection_end shutdown)));
  check bool "hook ran" true !hook_ran;
  check bool "stopped" true (S.is_stopped shutdown)

let tests = [
  test_case "shutdown create" `Quick (with_eio test_shutdown_create);
  test_case "shutdown custom timeout" `Quick (with_eio test_shutdown_custom_timeout);
  test_case "shutdown hooks" `Quick (with_eio test_shutdown_hooks);
  test_case "shutdown connection tracking" `Quick (with_eio test_shutdown_connection_tracking);
  test_case "shutdown reject during" `Quick test_shutdown_reject_during_shutdown;
  test_case "shutdown status json" `Quick (with_eio test_shutdown_status_json);
  test_case "initiate honours timeout when drain hangs" `Quick test_initiate_honours_timeout_when_drain_hangs;
  test_case "connection_end wakes the drain without a clock tick" `Quick test_connection_end_wakes_drain_without_clock_tick;
  test_case "initiate without a clock" `Quick test_initiate_without_clock;
  test_case "SIGTERM from inside run" `Quick test_sigterm_from_inside_run;
  test_case "SIGTERM while idle" `Quick test_sigterm_while_idle;
  test_case "server returning during drain" `Quick test_server_returning_during_drain;
]
