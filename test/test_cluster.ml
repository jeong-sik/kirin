(** Cluster supervisor tests.

    The first group pins the pure [compute_backoff_delay] /
    [should_give_up] / [next_recent_crashes] helpers that the supervisor
    loop drives. The second group forks: worker exit statuses and the
    give-up path of [start].

    This is its own executable because [Unix.fork] fails once the process
    has spawned any domain, and the main [test_kirin] suite spawns domains
    (Parallel, Pool). *)

open Alcotest

(* -- compute_backoff_delay ---------------------------------------- *)

let test_backoff_zero_when_alive_long_enough () =
  (* Worker lived [min_restart_interval] seconds → no sleep. *)
  let d =
    Kirin.Cluster.compute_backoff_delay
      ~last_spawn:100.0
      ~now:101.5
      ~min_restart_interval:1.0
  in
  check (float 0.0001) "no backoff" 0.0 d

let test_backoff_positive_on_fast_crash () =
  (* Worker crashed 0.3s after spawn under a 1.0s interval →
     supervisor must sleep ~0.7s before the next spawn. *)
  let d =
    Kirin.Cluster.compute_backoff_delay
      ~last_spawn:100.0
      ~now:100.3
      ~min_restart_interval:1.0
  in
  check (float 0.0001) "0.7s delay" 0.7 d

let test_backoff_zero_at_exact_boundary () =
  (* elapsed == min_restart_interval → no sleep (>= in the impl). *)
  let d =
    Kirin.Cluster.compute_backoff_delay
      ~last_spawn:0.0
      ~now:1.0
      ~min_restart_interval:1.0
  in
  check (float 0.0001) "boundary is fast-enough" 0.0 d

(* The wall clock moved back an hour between spawn and crash. The delay
   must stay within [min_restart_interval], not grow by the jump. *)
let test_backoff_clamped_when_clock_moves_back () =
  let d =
    Kirin.Cluster.compute_backoff_delay
      ~last_spawn:3700.0
      ~now:100.0
      ~min_restart_interval:1.0
  in
  check (float 0.0001) "at most min_restart_interval" 1.0 d

let test_recent_crashes_counts_clock_jump_as_fast () =
  let n =
    Kirin.Cluster.next_recent_crashes
      ~last_spawn:3700.0
      ~now:100.0
      ~min_restart_interval:1.0
      ~recent_crashes:3
  in
  check int "treated as a fast crash" 4 n

(* -- should_give_up ------------------------------------------------ *)

let test_give_up_under_cap () =
  check bool "below cap" false
    (Kirin.Cluster.should_give_up ~recent_crashes:9 ~max_consecutive_crashes:10)

let test_give_up_at_cap () =
  check bool "at cap" true
    (Kirin.Cluster.should_give_up ~recent_crashes:10 ~max_consecutive_crashes:10)

let test_give_up_above_cap () =
  check bool "above cap" true
    (Kirin.Cluster.should_give_up ~recent_crashes:11 ~max_consecutive_crashes:10)

(* -- next_recent_crashes ------------------------------------------ *)

let test_recent_crashes_resets_on_stable_run () =
  (* A spawn that lived through the interval is "stable enough" —
     the fast-crash counter resets to 1 on the next crash, not
     [recent + 1].  This is how the supervisor avoids declaring
     a crash loop after a long-running worker finally crashes once. *)
  let n =
    Kirin.Cluster.next_recent_crashes
      ~last_spawn:0.0
      ~now:5.0
      ~min_restart_interval:1.0
      ~recent_crashes:9
  in
  check int "reset to 1" 1 n

let test_recent_crashes_increments_on_fast_crash () =
  let n =
    Kirin.Cluster.next_recent_crashes
      ~last_spawn:0.0
      ~now:0.2
      ~min_restart_interval:1.0
      ~recent_crashes:3
  in
  check int "incremented" 4 n

(* The end-to-end invariant the supervisor needs: a worker that
   reliably crashes faster than [min_restart_interval] must hit the
   give-up condition within [max_consecutive_crashes] respawns.
   Simulate that without forking. *)
let test_crash_loop_gives_up_within_cap () =
  let min_restart_interval = 1.0 in
  let max_consecutive_crashes = 5 in
  let crashes = ref 0 in
  let last_spawn = ref 0.0 in
  let now = ref 0.1 in (* crashes 0.1s after every spawn *)
  let rec step () =
    crashes :=
      Kirin.Cluster.next_recent_crashes
        ~last_spawn:!last_spawn
        ~now:!now
        ~min_restart_interval
        ~recent_crashes:!crashes;
    if Kirin.Cluster.should_give_up
         ~recent_crashes:!crashes
         ~max_consecutive_crashes
    then !crashes
    else begin
      (* simulate spawn at [now], crash at [now + 0.1] *)
      last_spawn := !now;
      now := !now +. 0.1;
      step ()
    end
  in
  let final = step () in
  check int "give up at cap" max_consecutive_crashes final

(* -- spawn_worker exit status (forks) ------------------------------ *)

(* Exit code a test child uses when control returns from [spawn_worker]
   inside the child, i.e. when the child fell through into caller code. *)
let fell_through_exit_code = 99

let child_exit_status entry =
  let parent = Unix.getpid () in
  let spawned =
    match Kirin.Cluster.spawn_worker 1 entry with
    | w -> Ok w
    | exception e -> Error e
  in
  (* Whatever came back, a child that gets here must not run the rest of
     the test suite. *)
  if Unix.getpid () <> parent then Unix._exit fell_through_exit_code;
  match spawned with
  | Error e -> raise e
  | Ok w ->
    let rec reap () =
      match Unix.waitpid [] w.pid with
      | _, status -> status
      | exception Unix.Unix_error (Unix.EINTR, _, _) -> reap ()
    in
    reap ()

let show_status = function
  | Unix.WEXITED c -> Printf.sprintf "exit %d" c
  | Unix.WSIGNALED s -> Printf.sprintf "signal %d" s
  | Unix.WSTOPPED s -> Printf.sprintf "stopped %d" s

let check_exit name expected entry =
  let status = child_exit_status entry in
  check string name (show_status (Unix.WEXITED expected)) (show_status status)

let test_worker_exit_zero_on_return () =
  check_exit "returning worker" 0 (fun () -> ())

let test_worker_exit_nonzero_on_crash () =
  check_exit "crashing worker" 1 (fun () -> failwith "crash")

let test_worker_cancelled_does_not_fall_through () =
  check_exit "cancelled worker" 1 (fun () ->
    raise (Eio.Cancel.Cancelled (Failure "cancelled in child")))

(* -- give-up path (forks) ------------------------------------------ *)

(* One worker slot crashes on every start and the other stays up. With
   [crash_interval_s] and [crash_cap] the supervisor gives up after about
   [crash_cap * crash_interval_s] seconds. The healthy worker would live for
   [healthy_lifetime_s] unless the supervisor stops it. *)
let crash_interval_s = 0.05
let crash_cap = 3
let healthy_lifetime_s = 30.0

let read_file path =
  let ic = open_in path in
  Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
    really_input_string ic (in_channel_length ic))

let is_alive pid =
  match Unix.kill pid 0 with
  | () -> true
  | exception Unix.Unix_error (Unix.ESRCH, _, _) -> false

let run_crash_loop () =
  let marker = Filename.temp_file "kirin_cluster_" ".pid" in
  Sys.remove marker;
  (* The first child to create [marker] stays healthy and records its pid;
     every other child crashes at once. *)
  let entry () =
    match Unix.openfile marker [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL ] 0o600 with
    | fd ->
      Sys.set_signal Sys.sigterm Sys.Signal_default;
      let pid = string_of_int (Unix.getpid ()) in
      ignore (Unix.write_substring fd pid 0 (String.length pid) : int);
      Unix.close fd;
      Unix.sleepf healthy_lifetime_s
    | exception Unix.Unix_error (Unix.EEXIST, _, _) -> failwith "crash on start"
  in
  let parent = Unix.getpid () in
  let outcome =
    match
      Kirin.Cluster.start ~workers:2 ~min_restart_interval:crash_interval_s
        ~max_consecutive_crashes:crash_cap entry
    with
    | () -> Ok ()
    | exception e -> Error e
  in
  if Unix.getpid () <> parent then Unix._exit fell_through_exit_code;
  let healthy_pid = int_of_string (read_file marker) in
  let healthy_alive = is_alive healthy_pid in
  (* Never leave an orphan behind, even when the supervisor under test
     failed to stop it. *)
  if healthy_alive then begin
    Unix.kill healthy_pid Sys.sigkill;
    ignore (Unix.waitpid [] healthy_pid : int * Unix.process_status)
  end;
  Sys.remove marker;
  outcome, healthy_alive

let test_crash_loop_gives_up_and_reaps_workers () =
  let outcome, healthy_alive = run_crash_loop () in
  check bool "healthy worker stopped and reaped" false healthy_alive;
  match outcome with
  | Ok () -> fail "start returned normally after giving up"
  | Error (Kirin.Cluster.Crash_loop { worker = _; crashes }) ->
    check int "crashes at give-up" crash_cap crashes
  | Error e -> fail ("unexpected exception: " ^ Printexc.to_string e)

(* Invalid settings are rejected before any worker is forked. An entry
   point that runs would mean a fork happened. *)
let test_start_rejects_invalid_arguments () =
  let entry () = Unix._exit fell_through_exit_code in
  let rejects name start =
    match start () with
    | () -> fail (name ^ " accepted")
    | exception Invalid_argument _ -> ()
  in
  rejects "workers -1" (fun () -> Kirin.Cluster.start ~workers:(-1) entry);
  rejects "min_restart_interval 0" (fun () ->
    Kirin.Cluster.start ~workers:1 ~min_restart_interval:0.0 entry);
  rejects "min_restart_interval nan" (fun () ->
    Kirin.Cluster.start ~workers:1 ~min_restart_interval:Float.nan entry);
  rejects "max_consecutive_crashes 0" (fun () ->
    Kirin.Cluster.start ~workers:1 ~max_consecutive_crashes:0 entry)

let tests = [
  test_case "no backoff after stable run" `Quick test_backoff_zero_when_alive_long_enough;
  test_case "backoff on fast crash" `Quick test_backoff_positive_on_fast_crash;
  test_case "no backoff at exact boundary" `Quick test_backoff_zero_at_exact_boundary;
  test_case "backoff clamped when clock moves back" `Quick
    test_backoff_clamped_when_clock_moves_back;
  test_case "clock jump counts as fast crash" `Quick
    test_recent_crashes_counts_clock_jump_as_fast;
  test_case "give_up under cap" `Quick test_give_up_under_cap;
  test_case "give_up at cap" `Quick test_give_up_at_cap;
  test_case "give_up above cap" `Quick test_give_up_above_cap;
  test_case "recent_crashes resets after stable run" `Quick test_recent_crashes_resets_on_stable_run;
  test_case "recent_crashes increments on fast crash" `Quick test_recent_crashes_increments_on_fast_crash;
  test_case "crash loop hits cap" `Quick test_crash_loop_gives_up_within_cap;
  test_case "worker exits 0 on return" `Quick test_worker_exit_zero_on_return;
  test_case "worker exits 1 on crash" `Quick test_worker_exit_nonzero_on_crash;
  test_case "cancelled worker does not fall through" `Quick
    test_worker_cancelled_does_not_fall_through;
  test_case "crash loop gives up and reaps workers" `Quick
    test_crash_loop_gives_up_and_reaps_workers;
  test_case "start rejects invalid arguments" `Quick
    test_start_rejects_invalid_arguments;
]

let () = run "Cluster" [ ("Cluster", tests) ]
