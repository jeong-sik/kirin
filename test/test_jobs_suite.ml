(** Jobs tests (Phase 9) -- Eio-native *)

open Alcotest

module J = Kirin.Jobs

(** Run test body inside Eio runtime with switch and clock *)
let with_eio_jobs f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  f ~sw ~clock

let test_jobs_create () =
  with_eio_jobs @@ fun ~sw ~clock ->
  let queue = J.create ~sw ~clock ~workers:2 () in
  check bool "running" true (J.is_running queue);
  check int "pending" 0 (J.pending_count queue);
  J.stop queue

let test_jobs_submit () =
  with_eio_jobs @@ fun ~sw ~clock ->
  let queue = J.create ~sw ~clock ~workers:2 () in
  let job_id = J.submit queue (fun () -> "result") in
  check bool "has job id" true (String.length job_id > 0);
  J.stop queue

let test_jobs_submit_and_wait () =
  with_eio_jobs @@ fun ~sw ~clock ->
  let queue = J.create ~sw ~clock ~workers:2 () in
  let result = J.submit_and_wait queue (fun () -> "hello") in
  (match result with
   | J.Completed v -> check string "completed" "hello" v
   | J.Failed e -> fail ("Failed: " ^ Printexc.to_string e)
   | _ -> fail "Unexpected status");
  J.stop queue

let test_jobs_run_sync () =
  let result = J.run_sync (fun () -> 42) in
  check int "sync result" 42 result

let test_jobs_run_once () =
  with_eio_jobs @@ fun ~sw:_ ~clock ->
  let result = J.run_once ~clock (fun () -> "done") in
  match result with
  | J.Completed v -> check string "completed" "done" v
  | J.Failed e -> fail ("Failed: " ^ Printexc.to_string e)
  | _ -> fail "Unexpected status"

let test_jobs_stats () =
  with_eio_jobs @@ fun ~sw ~clock ->
  let queue = J.create ~sw ~clock ~workers:2 () in
  let _ = J.submit queue (fun () -> 1) in
  let _ = J.submit queue (fun () -> 2) in
  let stats = J.stats queue in
  check int "submitted" 2 stats.total_submitted;
  J.stop queue

let test_jobs_cancel () =
  with_eio_jobs @@ fun ~sw ~clock ->
  let queue = J.create ~sw ~clock ~workers:1 () in
  let job_id = J.submit queue (fun () -> "result") in
  let cancelled = J.cancel queue job_id in
  check bool "cancelled" true cancelled;
  check int "pending after cancel" 0 (J.pending_count queue);
  J.stop queue

let test_jobs_clear () =
  with_eio_jobs @@ fun ~sw ~clock ->
  let queue = J.create ~sw ~clock ~workers:1 () in
  let _ = J.submit queue (fun () -> 1) in
  let _ = J.submit queue (fun () -> 2) in
  let _ = J.submit queue (fun () -> 3) in
  let cleared = J.clear queue in
  check int "cleared count" 3 cleared;
  check int "pending after clear" 0 (J.pending_count queue);
  J.stop queue

let test_jobs_priority () =
  with_eio_jobs @@ fun ~sw ~clock ->
  let queue = J.create ~sw ~clock ~workers:1 () in
  let _ = J.submit ~priority:J.Low queue (fun () -> "low") in
  let _ = J.submit ~priority:J.Critical queue (fun () -> "critical") in
  let _ = J.submit ~priority:J.Normal queue (fun () -> "normal") in
  (* Jobs should be ordered: Critical, Normal, Low *)
  let stats = J.stats queue in
  check int "all queued" 3 stats.queue_size;
  J.stop queue

let test_jobs_try_status_known_and_unknown () =
  with_eio_jobs @@ fun ~sw ~clock ->
  let queue = J.create ~sw ~clock ~workers:2 () in
  let id = J.submit queue (fun () -> 42) in
  (match J.try_status queue id with
   | Ok _ -> ()
   | Error `Unknown_job -> fail "known job_id should not be Unknown_job");
  (match J.try_status queue "bogus_id" with
   | Ok _ -> fail "bogus id should not return Ok"
   | Error `Unknown_job -> ());
  J.stop queue

let test_jobs_try_wait_known_and_unknown () =
  with_eio_jobs @@ fun ~sw ~clock ->
  let queue = J.create ~sw ~clock ~workers:2 () in
  let id = J.submit queue (fun () -> "done") in
  (match J.try_wait queue id with
   | Ok (J.Completed "done") -> ()
   | Ok other ->
       fail (Printf.sprintf "unexpected status: %s"
               (match other with
                | J.Pending -> "Pending"
                | J.Running -> "Running"
                | J.Completed _ -> "Completed(other)"
                | J.Failed _ -> "Failed"))
   | Error `Unknown_job -> fail "known job_id should not be Unknown_job"
   | Error `Stopped -> fail "queue is running, not stopped");
  (match J.try_wait queue "bogus_id" with
   | Ok _ -> fail "bogus id should not return Ok"
   | Error `Unknown_job -> ()
   | Error `Stopped -> fail "queue is running, not stopped");
  J.stop queue

(* The tests below wait in a forked fiber, so a wait that ignores
   cancellation or misses its wake-up cannot hang the suite. [guard_s] is 20x
   [inner_timeout_s], so no test depends on a tight wall-clock margin. When
   the guard expires, [unstick] releases the stuck fiber (the switch could
   not close otherwise) and the test fails. *)
let guard_s = 1.0
let inner_timeout_s = 0.05

let observe ~sw ~clock ~unstick body =
  let outcome, set_outcome = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () -> Eio.Promise.resolve set_outcome (body ()));
  match
    Eio.Time.with_timeout clock guard_s (fun () ->
      Ok (Eio.Promise.await outcome))
  with
  | Ok v -> Some v
  | Error `Timeout -> unstick (); None

let show_wait = function
  | Ok (J.Completed _) -> "Ok Completed"
  | Ok (J.Failed _) -> "Ok Failed"
  | Ok J.Pending -> "Ok Pending"
  | Ok J.Running -> "Ok Running"
  | Error `Unknown_job -> "Error Unknown_job"
  | Error `Stopped -> "Error Stopped"

let test_jobs_wait_is_cancellable () =
  with_eio_jobs @@ fun ~sw ~clock ->
  let queue = J.create ~sw ~clock ~workers:1 () in
  let gate, open_gate = Eio.Promise.create () in
  let id = J.submit queue (fun () -> Eio.Promise.await gate; "done") in
  let seen =
    observe ~sw ~clock ~unstick:(fun () -> Eio.Promise.resolve open_gate ())
      (fun () ->
        Eio.Time.with_timeout clock inner_timeout_s (fun () ->
          Ok (J.try_wait queue id)))
  in
  if not (Eio.Promise.is_resolved gate) then Eio.Promise.resolve open_gate ();
  J.stop queue;
  match seen with
  | Some (Error `Timeout) -> ()
  | Some (Ok r) -> fail ("wait returned before the job finished: " ^ show_wait r)
  | None -> fail "Eio.Time.with_timeout could not cancel try_wait"

let test_jobs_wait_on_cancelled_job_returns () =
  with_eio_jobs @@ fun ~sw ~clock ->
  let queue = J.create ~sw ~clock ~workers:0 () in
  let id = J.submit queue (fun () -> "never") in
  let waiting, set_waiting = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
    Eio.Promise.await waiting;
    Eio.Fiber.yield ();
    ignore (J.cancel queue id : bool));
  let seen =
    observe ~sw ~clock ~unstick:(fun () -> J.stop queue) (fun () ->
      Eio.Promise.resolve set_waiting ();
      J.try_wait queue id)
  in
  J.stop queue;
  match seen with
  | Some (Error `Unknown_job) -> ()
  | Some r -> fail ("unexpected wait result: " ^ show_wait r)
  | None -> fail "waiter on a cancelled job was not woken"

let test_jobs_wait_on_cleared_job_returns () =
  with_eio_jobs @@ fun ~sw ~clock ->
  let queue = J.create ~sw ~clock ~workers:0 () in
  let id = J.submit queue (fun () -> "never") in
  let waiting, set_waiting = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
    Eio.Promise.await waiting;
    Eio.Fiber.yield ();
    ignore (J.clear queue : int));
  let seen =
    observe ~sw ~clock ~unstick:(fun () -> J.stop queue) (fun () ->
      Eio.Promise.resolve set_waiting ();
      J.try_wait queue id)
  in
  J.stop queue;
  match seen with
  | Some (Error `Unknown_job) -> ()
  | Some r -> fail ("unexpected wait result: " ^ show_wait r)
  | None -> fail "waiter on a cleared job was not woken"

let test_jobs_wait_after_stop_returns_stopped () =
  with_eio_jobs @@ fun ~sw ~clock ->
  let queue = J.create ~sw ~clock ~workers:0 () in
  let id = J.submit queue (fun () -> "never") in
  J.stop queue;
  let seen =
    observe ~sw ~clock
      ~unstick:(fun () -> ignore (J.cancel queue id : bool); J.stop queue)
      (fun () -> J.try_wait queue id)
  in
  match seen with
  | Some (Error `Stopped) -> ()
  | Some r -> fail ("unexpected wait result: " ^ show_wait r)
  | None -> fail "wait on a Pending job of a stopped queue never returned"

(* A job that fails while the queue stops goes back to Pending, where no
   worker will take it. Its waiter must be woken and told [`Stopped]. *)
let test_jobs_wait_on_job_requeued_after_stop () =
  with_eio_jobs @@ fun ~sw ~clock ->
  let queue = J.create ~sw ~clock ~workers:1 () in
  let started, set_started = Eio.Promise.create () in
  let gate, open_gate = Eio.Promise.create () in
  let id =
    J.submit ~max_retries:2 queue (fun () ->
      Eio.Promise.resolve set_started ();
      Eio.Promise.await gate;
      failwith "boom")
  in
  Eio.Fiber.fork ~sw (fun () ->
    Eio.Promise.await started;
    J.stop queue;
    Eio.Promise.resolve open_gate ());
  let seen =
    observe ~sw ~clock
      ~unstick:(fun () -> ignore (J.cancel queue id : bool); J.stop queue)
      (fun () -> J.try_wait queue id)
  in
  match seen with
  | Some (Error `Stopped) -> ()
  | Some r -> fail ("unexpected wait result: " ^ show_wait r)
  | None -> fail "waiter on a job requeued after stop was not woken"

(* Cancelling the switch that owns the workers must end them; [create]
   documents that the queue stops when its switch is cancelled. *)
let test_jobs_workers_end_when_switch_cancelled () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  Eio.Switch.run @@ fun outer ->
  let queue = ref None in
  let seen =
    observe ~sw:outer ~clock
      ~unstick:(fun () -> Option.iter J.stop !queue)
      (fun () ->
        match
          Eio.Switch.run (fun sw ->
            queue := Some (J.create ~sw ~clock ~workers:2 ());
            failwith "cancel the queue's switch")
        with
        | () -> `Returned
        | exception Failure _ -> `Cancelled)
  in
  match seen with
  | Some `Cancelled -> ()
  | Some `Returned -> fail "switch body was expected to raise"
  | None -> fail "worker fibers ignored the cancelled switch"

let test_jobs_try_submit_ok () =
  with_eio_jobs @@ fun ~sw ~clock ->
  let queue = J.create ~sw ~clock ~workers:2 () in
  (match J.try_submit queue (fun () -> "x") with
   | Ok id -> check bool "got id" true (String.length id > 0)
   | Error (`Queue_full | `Stopped) -> fail "fresh queue should accept");
  J.stop queue

let test_jobs_try_submit_queue_full () =
  with_eio_jobs @@ fun ~sw ~clock ->
  (* Tiny capacity. Workers=0 ensures nothing drains during the test. *)
  let queue = J.create ~sw ~clock ~workers:0 ~max_queue_size:2 () in
  (match J.try_submit queue (fun () -> "a") with
   | Ok _ -> ()
   | Error (`Queue_full | `Stopped) -> fail "1st submit should succeed");
  (match J.try_submit queue (fun () -> "b") with
   | Ok _ -> ()
   | Error (`Queue_full | `Stopped) -> fail "2nd submit should succeed");
  (match J.try_submit queue (fun () -> "c") with
   | Ok _ -> fail "3rd submit should be rejected"
   | Error `Queue_full -> ()
   | Error `Stopped -> fail "queue is running, not stopped");
  J.stop queue

let test_jobs_submit_still_raises_when_full () =
  with_eio_jobs @@ fun ~sw ~clock ->
  let queue = J.create ~sw ~clock ~workers:0 ~max_queue_size:1 () in
  let _ = J.submit queue (fun () -> "x") in
  (match J.submit queue (fun () -> "y") with
   | _ -> fail "submit should raise on full queue"
   | exception Failure _ -> ());
  J.stop queue

(* On main, [submit] raised [Failure] inside [Eio.Mutex.use_rw], which
   poisons the mutex: every later call on the queue raised
   [Eio.Mutex.Poisoned]. A rejection must leave the queue usable. *)
let test_jobs_queue_usable_after_full_rejection () =
  with_eio_jobs @@ fun ~sw ~clock ->
  let queue = J.create ~sw ~clock ~workers:0 ~max_queue_size:1 () in
  let first = J.submit queue (fun () -> "a") in
  (match J.submit queue (fun () -> "b") with
   | _ -> fail "submit on a full queue should raise"
   | exception Failure _ -> ());
  (match J.try_submit queue (fun () -> "b") with
   | Ok _ -> fail "try_submit on a full queue should be rejected"
   | Error `Queue_full -> ()
   | Error `Stopped -> fail "queue is running, not stopped");
  check int "pending after rejections" 1 (J.pending_count queue);
  check bool "cancel frees the slot" true (J.cancel queue first);
  (match J.try_submit queue (fun () -> "c") with
   | Ok _ -> ()
   | Error (`Queue_full | `Stopped) -> fail "freed slot should accept a job");
  check int "pending after resubmit" 1 (J.pending_count queue);
  J.stop queue

(* After [stop] no worker takes jobs, so an accepted job would stay Pending
   forever. Both submit paths must refuse instead. *)
let test_jobs_submit_after_stop_rejected () =
  with_eio_jobs @@ fun ~sw ~clock ->
  let queue = J.create ~sw ~clock ~workers:1 () in
  J.stop queue;
  (match J.try_submit queue (fun () -> "late") with
   | Ok _ -> fail "stopped queue accepted a job that will never run"
   | Error `Stopped -> ()
   | Error `Queue_full -> fail "empty queue reported Queue_full");
  (match J.submit queue (fun () -> "late") with
   | _ -> fail "submit on a stopped queue should raise"
   | exception Failure _ -> ());
  check int "nothing pending" 0 (J.pending_count queue)

let tests = [
  test_case "jobs create" `Quick test_jobs_create;
  test_case "jobs submit" `Quick test_jobs_submit;
  test_case "jobs submit and wait" `Quick test_jobs_submit_and_wait;
  test_case "jobs run_sync" `Quick test_jobs_run_sync;
  test_case "jobs run_once" `Quick test_jobs_run_once;
  test_case "jobs stats" `Quick test_jobs_stats;
  test_case "jobs cancel" `Quick test_jobs_cancel;
  test_case "jobs clear" `Quick test_jobs_clear;
  test_case "jobs priority" `Quick test_jobs_priority;
  test_case "jobs try_status known and unknown" `Quick
    test_jobs_try_status_known_and_unknown;
  test_case "jobs try_wait known and unknown" `Quick
    test_jobs_try_wait_known_and_unknown;
  test_case "jobs wait is cancellable" `Quick test_jobs_wait_is_cancellable;
  test_case "jobs wait on cancelled job returns" `Quick
    test_jobs_wait_on_cancelled_job_returns;
  test_case "jobs wait on cleared job returns" `Quick
    test_jobs_wait_on_cleared_job_returns;
  test_case "jobs wait after stop returns Stopped" `Quick
    test_jobs_wait_after_stop_returns_stopped;
  test_case "jobs wait on job requeued after stop" `Quick
    test_jobs_wait_on_job_requeued_after_stop;
  test_case "jobs workers end when switch cancelled" `Quick
    test_jobs_workers_end_when_switch_cancelled;
  test_case "jobs try_submit ok" `Quick test_jobs_try_submit_ok;
  test_case "jobs try_submit queue full" `Quick test_jobs_try_submit_queue_full;
  test_case "jobs submit still raises when full" `Quick
    test_jobs_submit_still_raises_when_full;
  test_case "jobs queue usable after full rejection" `Quick
    test_jobs_queue_usable_after_full_rejection;
  test_case "jobs submit after stop rejected" `Quick
    test_jobs_submit_after_stop_rejected;
]
