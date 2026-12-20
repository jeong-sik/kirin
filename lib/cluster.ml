(** Kirin Cluster - Multi-process Scale Up (PM2 style)

    This module enables scaling across multiple CPU cores using operating system processes.
    It uses SO_REUSEPORT to allow multiple processes to bind to the same port.

    {b Benefits:}
    - Resilience: If one worker crashes, others keep running.
    - Isolation: Independent GC heaps per worker.
    - Performance: True parallelism without GIL or GC pauses affecting peers.

    {b Usage:}
    {[ 
      let () = Kirin.Cluster.start ~workers:4 (fun () ->
        Kirin.start ~port:8000 @@ routes
      )
    ]}
*)

open Unix

(** Worker process info *)
type worker = {
  pid : int;
  id : int;
}

(** Cluster state *)
type t = {
  workers : (int, worker) Hashtbl.t;
  master_pid : int;
}

(* Per-worker-id restart bookkeeping for the supervisor.

   [last_spawn] is the wall-clock time of the most recent spawn for
   that worker id.  [recent_crashes] counts consecutive crashes that
   happened *faster than [min_restart_interval]* — the supervisor
   uses this to detect a crash loop and give up before it pegs a CPU
   forking dead children. *)
type restart_state = {
  mutable last_spawn : float;
  mutable recent_crashes : int;
}

(** Minimum spacing between two spawns of the *same* worker id.  A
    crash that happens faster than this counts toward
    [max_consecutive_crashes] and triggers a sleep before the
    respawn. *)
let default_min_restart_interval = 1.0

(** Hard cap on consecutive fast crashes for a single worker id
    before the supervisor gives up: [start] stops the other workers and
    raises [Crash_loop].  Without
    this cap a worker that reliably raises on startup (port already
    bound, config invalid, missing secret) would let the supervisor
    fork-bomb the host. *)
let default_max_consecutive_crashes = 10

(** Raised by {!start} when one worker slot keeps crashing faster than
    [min_restart_interval]. [crashes] is the number of consecutive fast
    crashes that triggered it. *)
exception Crash_loop of { worker : int; crashes : int }

(** Exit status of a worker process whose entry point returned. *)
let worker_exit_ok = 0

(** Exit status of a worker process whose entry point raised. *)
let worker_exit_crashed = 1

(** Seconds between [last_spawn] and [now]. The supervisor reads the wall
    clock, which can move back; a negative difference counts as zero so the
    backoff never grows by the size of the jump. *)
let elapsed_since ~last_spawn ~now = Float.max 0.0 (now -. last_spawn)

(** Pure decision: how long should the supervisor sleep before the
    next respawn?  [<=0.0] means spawn immediately. Never more than
    [min_restart_interval]. *)
let compute_backoff_delay ~last_spawn ~now ~min_restart_interval =
  let elapsed = elapsed_since ~last_spawn ~now in
  if elapsed >= min_restart_interval then 0.0
  else min_restart_interval -. elapsed

(** Pure decision: has this worker id crashed too many times in a row
    fast enough to be considered an unrecoverable crash loop? *)
let should_give_up ~recent_crashes ~max_consecutive_crashes =
  recent_crashes >= max_consecutive_crashes

(** Pure decision: update the recent-crash counter for the *current*
    crash.  A crash that happened slower than [min_restart_interval]
    resets the counter (the previous spawn is considered "stable
    enough"); a fast crash increments it. *)
let next_recent_crashes ~last_spawn ~now ~min_restart_interval ~recent_crashes =
  let elapsed = elapsed_since ~last_spawn ~now in
  if elapsed >= min_restart_interval then 1
  else recent_crashes + 1

(** Create a socket with SO_REUSEPORT *)
let create_socket _port =
  let sock = socket PF_INET SOCK_STREAM 0 in
  setsockopt sock SO_REUSEADDR true;  (* OCaml Unix doesn't expose SO_REUSEPORT directly in older versions, 
     but modern Linux/macOS support it. We assume Eio/Cohttp handles the actual binding
     if we let the workers bind independently. 
     
     Actually, the best way in OCaml is to bind in master and inherit the FD, 
     OR use SO_REUSEPORT in each worker.
     
     Simplest strategy: Let workers bind independently with reuse_port=true if supported.
  *)
  sock

(** Exit code of the forked child: run [entry_point] and map the outcome. *)
let child_exit_code id entry_point =
  match
    Logger.info "[Worker %d] Started (PID: %d)" id (getpid ());
    entry_point ()
  with
  | () -> worker_exit_ok
  | exception e ->
    Logger.error "[Worker %d] Crashed: %s" id (Printexc.to_string e);
    worker_exit_crashed

(** Body of the forked child. It shares the master's stack, so nothing may
    return or raise out of it: control would fall through into the
    master's code and the child would become a second supervisor. Every
    outcome therefore ends in [Unix._exit], which also skips the [at_exit]
    handlers the child inherited. An exception here, including
    [Eio.Cancel.Cancelled], has no caller left to propagate to; ending the
    process with a failure status is how the child reports it. *)
let run_child id entry_point =
  let code =
    match child_exit_code id entry_point with
    | code -> code
    | exception _ -> worker_exit_crashed (* the logger raised *)
  in
  (match flush_all () with
   | () -> ()
   | exception Sys_error _ -> ());
  Unix._exit code

(** Spawn a worker process. In the child this never returns: the process
    exits with [worker_exit_ok] or [worker_exit_crashed]. Buffered output is
    flushed before [fork] so the child cannot write the parent's pending
    output a second time. *)
let spawn_worker id entry_point =
  flush_all ();
  match fork () with
  | 0 -> run_child id entry_point
  | pid -> { pid; id }

(** Send SIGTERM to every tracked worker and wait until each has exited, so
    no worker outlives a supervisor that stops. *)
let terminate_workers cluster =
  let signal pid _ =
    match kill pid Sys.sigterm with
    | () -> ()
    | exception Unix_error (ESRCH, _, _) -> () (* already reaped *)
  in
  let rec reap pid =
    match waitpid [] pid with
    | _ -> ()
    | exception Unix_error (EINTR, _, _) -> reap pid
    | exception Unix_error (ECHILD, _, _) -> () (* already reaped *)
  in
  Hashtbl.iter signal cluster.workers;
  Hashtbl.iter (fun pid _ -> reap pid) cluster.workers;
  Hashtbl.reset cluster.workers

(** Start the cluster *)
let start
    ?(workers = 0)
    ?(min_restart_interval = default_min_restart_interval)
    ?(max_consecutive_crashes = default_max_consecutive_crashes)
    entry_point =
  if workers < 0 then
    invalid_arg "Cluster.start: workers must be >= 0";
  if not (Float.is_finite min_restart_interval && min_restart_interval > 0.0)
  then
    invalid_arg "Cluster.start: min_restart_interval must be finite and > 0";
  if max_consecutive_crashes < 1 then
    invalid_arg "Cluster.start: max_consecutive_crashes must be >= 1";
  let num_workers = if workers > 0 then workers else Domain.recommended_domain_count () in
  Logger.info "[Master] Starting %d workers..." num_workers;

  let cluster = {
    workers = Hashtbl.create num_workers;
    master_pid = getpid ();
  } in

  (* Per-worker-id bookkeeping: how recently this slot last spawned,
     and how many consecutive fast crashes it has accumulated.  Keyed
     by worker [id], not [pid], because the [pid] changes on every
     respawn but the slot identity is the [id]. *)
  let restart_states : (int, restart_state) Hashtbl.t =
    Hashtbl.create num_workers
  in
  let record_spawn id =
    match Hashtbl.find_opt restart_states id with
    | Some st -> st.last_spawn <- gettimeofday ()
    | None ->
      Hashtbl.add restart_states id
        { last_spawn = gettimeofday (); recent_crashes = 0 }
  in

  (* Fork a worker for slot [id] and track it. A [fork] failure caused by a
     resource limit (EAGAIN, ENOMEM) can clear up, so the slot is kept:
     wait [min_restart_interval] and try again. *)
  let rec spawn_slot id =
    match spawn_worker id entry_point with
    | w ->
      Hashtbl.replace cluster.workers w.pid w;
      record_spawn w.id
    | exception Unix_error ((EAGAIN | ENOMEM) as err, "fork", _) ->
      Logger.warn "[Master] fork for worker %d failed (%s); retrying in %.2fs"
        id (error_message err) min_restart_interval;
      sleepf min_restart_interval;
      spawn_slot id
  in

  (* Respawn worker [id] with backoff, or raise [Crash_loop] once the slot
     has exceeded [max_consecutive_crashes] fast crashes. *)
  let respawn_with_backoff id =
    let now = gettimeofday () in
    let st =
      match Hashtbl.find_opt restart_states id with
      | Some st -> st
      | None ->
        let st = { last_spawn = now; recent_crashes = 0 } in
        Hashtbl.add restart_states id st;
        st
    in
    st.recent_crashes <-
      next_recent_crashes
        ~last_spawn:st.last_spawn
        ~now
        ~min_restart_interval
        ~recent_crashes:st.recent_crashes;
    if should_give_up
         ~recent_crashes:st.recent_crashes
         ~max_consecutive_crashes
    then begin
      Logger.error
        "[Master] Worker %d crashed %d times in under %.1fs each — giving up"
        id st.recent_crashes min_restart_interval;
      raise (Crash_loop { worker = id; crashes = st.recent_crashes })
    end;
    let delay =
      compute_backoff_delay
        ~last_spawn:st.last_spawn
        ~now
        ~min_restart_interval
    in
    if delay > 0.0 then begin
      Logger.warn
        "[Master] Worker %d respawning too fast — sleeping %.2fs (crash #%d)"
        id delay st.recent_crashes;
      sleepf delay
    end;
    spawn_slot id
  in

  (* Supervisor loop. It never returns: it raises [Crash_loop], or
     [Unix_error ECHILD] when no child is left to wait for. *)
  let rec supervise () =
    match wait () with
    | exception Unix_error (EINTR, _, _) -> supervise ()
    | pid, status ->
      (match Hashtbl.find_opt cluster.workers pid with
       | None -> () (* a child the cluster did not start *)
       | Some w ->
         Hashtbl.remove cluster.workers pid;
         let reason = match status with
           | WEXITED c -> Printf.sprintf "exit code %d" c
           | WSIGNALED s -> Printf.sprintf "signal %d" s
           | WSTOPPED s -> Printf.sprintf "stopped %d" s
         in
         Logger.warn "[Master] Worker %d (PID %d) died: %s. Respawning..."
           w.id pid reason;
         respawn_with_backoff w.id);
      supervise ()
  in
  let run () =
    for i = 1 to num_workers do
      spawn_slot i
    done;
    supervise ()
  in
  (* Whatever stops the supervisor, the workers it started stop with it:
     otherwise they would keep the port bound after [start] has gone. *)
  match run () with
  | v -> v
  | exception e ->
    let bt = Printexc.get_raw_backtrace () in
    terminate_workers cluster;
    Printexc.raise_with_backtrace e bt
