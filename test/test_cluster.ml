(** Cluster supervisor tests.

    The first group pins the pure [compute_backoff_delay] /
    [should_give_up] / [next_recent_crashes] helpers that the supervisor
    loop drives. The second group forks. How a cluster is stopped from
    outside is tested in test/lifecycle.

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

(* -- start (forks) ------------------------------------------------- *)

(* The status of a child that comes back out of [start] and would go on with the
   tests. *)
let came_back = 99

(* More seconds than any worker here lives: each of its ends is a quick one. *)
let always_quick = 600.0

(* How [start] ended, and what it wrote to the log. *)
let run_cluster ?workers ?min_restart_interval ?max_consecutive_crashes entry_point =
  let log = Filename.temp_file "kirin_cluster_" ".log" in
  let parent = Unix.getpid () in
  Fun.protect ~finally:(fun () -> Sys.remove log) @@ fun () ->
  let outcome =
    Out_channel.with_open_bin log @@ fun output ->
    Kirin.Logger.configure ~format:`Text ~output ();
    let outcome =
      match
        Kirin.Cluster.start ?workers ?min_restart_interval ?max_consecutive_crashes entry_point
      with
      | () -> Ok ()
      | exception exn -> Error exn
    in
    if Unix.getpid () <> parent then Unix._exit came_back;
    Kirin.Logger.configure ~format:`Json ~output:stderr ();
    outcome
  in
  (outcome, In_channel.with_open_bin log In_channel.input_all)

let check_log log wanted =
  if not (Test_responses.contains log wanted) then failf "%S is not in the log: %s" wanted log

let check_status ?raised status entry_point =
  let outcome, log =
    run_cluster ~workers:1 ~min_restart_interval:always_quick ~max_consecutive_crashes:1
      entry_point
  in
  check_log log (Printf.sprintf "Worker 1 has ended with the status %d" status);
  Option.iter (fun why -> check_log log ("Worker 1 raised " ^ why)) raised;
  match outcome with
  | Error (Kirin.Cluster.Crash_loop { worker = 1; crashes = 1 }) -> ()
  | Ok () -> fail "start returned"
  | Error exn -> fail (Printexc.to_string exn)

let test_statuses () =
  check_status 0 ignore;
  let failure = Failure "crash" in
  check_status 1 (fun () -> raise failure) ~raised:(Printexc.to_string failure);
  let cancelled = Eio.Cancel.Cancelled (Failure "cancelled in child") in
  check_status 1 (fun () -> raise cancelled) ~raised:(Printexc.to_string cancelled);
  check_status 7 (fun () -> Unix._exit 7)

let is_alive pid =
  match Unix.kill pid 0 with
  | () -> true
  | exception Unix.Unix_error (Unix.ESRCH, _, _) -> false

(* The numbers that the workers have written to the file [path]. *)
let numbers path =
  In_channel.with_open_bin path In_channel.input_all
  |> String.split_on_char '\n' |> List.filter_map int_of_string_opt

let with_notes fn =
  let path = Filename.temp_file "kirin_cluster_" ".notes" in
  let note number =
    let file = Unix.openfile path [ O_WRONLY; O_APPEND ] 0 in
    let line = string_of_int number ^ "\n" in
    ignore (Unix.write_substring file line 0 (String.length line) : int);
    Unix.close file
  in
  Fun.protect ~finally:(fun () -> Sys.remove path) (fun () -> fn ~note ~notes:(fun () -> numbers path))

(* One worker crashes on every start, and the other one does well until it is
   stopped. *)
let test_crash_loop_stops_the_others () =
  with_notes @@ fun ~note ~notes ->
  let claimed = Filename.temp_file "kirin_cluster_" ".claimed" in
  Sys.remove claimed;
  let entry_point () =
    (* Only one process can create this file. *)
    match Unix.openfile claimed [ O_CREAT; O_EXCL; O_WRONLY ] 0o600 with
    | _ -> note (Unix.getpid ()); Unix.sleepf 600.
    | exception Unix.Unix_error (EEXIST, _, _) -> failwith "crash on start"
  in
  let outcome, log =
    run_cluster ~workers:2 ~min_restart_interval:0.1 ~max_consecutive_crashes:3 entry_point
  in
  Sys.remove claimed;
  check bool "the good one is gone" false (List.exists is_alive (notes ()));
  match outcome with
  | Error (Kirin.Cluster.Crash_loop { worker = _; crashes }) -> check int "how often" 3 crashes
  | Ok () -> failf "start returned: %s" log
  | Error exn -> failf "%s: %s" (Printexc.to_string exn) log

(* A worker that has ended after a good while is started again, every time, until
   somebody stops the cluster. *)
let test_restarts () =
  let sigint = Sys.signal Sys.sigint Signal_ignore in
  Fun.protect ~finally:(fun () -> Sys.set_signal Sys.sigint sigint) @@ fun () ->
  with_notes @@ fun ~note ~notes ->
  let master = Unix.getpid () and enough = 4 in
  let entry_point () =
    note (Unix.getpid ());
    if List.length (notes ()) = enough then Unix.kill master Sys.sigterm;
    Unix.sleepf 0.3
  in
  let outcome, log =
    run_cluster ~workers:1 ~min_restart_interval:0.1 ~max_consecutive_crashes:2 entry_point
  in
  (match outcome with
   | Ok () -> ()
   | Error exn -> failf "%s: %s" (Printexc.to_string exn) log);
  check int "a process for each start" enough (List.length (List.sort_uniq compare (notes ())));
  check (list bool) "all are gone" (List.init enough (fun _ -> false))
    (List.map is_alive (notes ()));
  check bool "SIGINT does again what it did before" true
    (Sys.signal Sys.sigint Signal_ignore = Signal_ignore)

(* They are rejected before any worker is started. *)
let test_invalid_arguments () =
  let rejects name start =
    match start (fun () -> Unix._exit came_back) with
    | () -> fail (name ^ " accepted")
    | exception Invalid_argument _ -> ()
  in
  rejects "workers -1" (Kirin.Cluster.start ~workers:(-1));
  rejects "min_restart_interval 0" (Kirin.Cluster.start ~workers:1 ~min_restart_interval:0.0);
  rejects "min_restart_interval nan"
    (Kirin.Cluster.start ~workers:1 ~min_restart_interval:Float.nan);
  rejects "max_consecutive_crashes 0" (Kirin.Cluster.start ~workers:1 ~max_consecutive_crashes:0);
  rejects "grace -1" (Kirin.Cluster.start ~workers:1 ~grace:(-1.0));
  rejects "grace nan" (Kirin.Cluster.start ~workers:1 ~grace:Float.nan)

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
  test_case "the status of a worker" `Quick test_statuses;
  test_case "a crash loop stops the others" `Quick test_crash_loop_stops_the_others;
  test_case "restarts" `Quick test_restarts;
  test_case "invalid arguments" `Quick test_invalid_arguments;
]

let () = run "Cluster" [ ("Cluster", tests) ]
