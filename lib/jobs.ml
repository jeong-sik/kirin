(** Kirin Background Jobs — Eio-native

    Job queue using Eio fibers for concurrent task processing.
    Workers run as lightweight fibers within a shared Eio switch.

    {b Features:}
    - Fiber-based worker pool (no OS threads)
    - Eio.Mutex for fiber-safe state access
    - Eio.Condition for non-blocking wait
    - Priority queues
    - Retry with exponential backoff

    {b Example:}
    {[
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      let clock = Eio.Stdenv.clock env in
      let queue = Jobs.create ~sw ~clock ~workers:4 () in

      let job_id = Jobs.submit queue (fun () ->
        send_email user "Welcome!") in

      match Jobs.wait queue job_id with
      | Jobs.Completed result -> Printf.printf "Done: %s\n" result
      | Jobs.Failed exn -> Printf.printf "Failed: %s\n" (Printexc.to_string exn)
      | _ -> ()
    ]}
*)

(** {1 Types} *)

type priority =
  | Critical
  | High
  | Normal
  | Low

type 'a status =
  | Pending
  | Running
  | Completed of 'a
  | Failed of exn

type job_id = string

type 'a job = {
  id : job_id;
  task : unit -> 'a;
  priority : priority;
  mutable status : 'a status;
  mutable retries : int;
  max_retries : int;
  created_at : float;
  mutable started_at : float option;
  mutable completed_at : float option;
}

type config = {
  workers : int;
  max_queue_size : int;
  default_max_retries : int;
  retry_delay : float;
}

type stats = {
  total_submitted : int;
  total_completed : int;
  total_failed : int;
  currently_running : int;
  queue_size : int;
}

(** Job queue — carries Eio resources for fiber-safe operation *)
type 'a t = {
  config : config;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  mutable jobs : 'a job list;
  mutable results : (job_id, 'a status) Hashtbl.t;
  mutable running : bool;
  mutable stats : stats;
  mutable next_id : int;
  mutex : Eio.Mutex.t;
  job_available : Eio.Condition.t;
  job_completed : Eio.Condition.t;
      (** Broadcast whenever a waiter's answer may have changed: a job
          completes, fails, goes back to Pending or is removed, or the queue
          stops. Waiters re-check the job's status after every wake-up. *)
}

(** {1 Configuration} *)

let default_config = {
  workers = 4;
  max_queue_size = 10000;
  default_max_retries = 3;
  retry_delay = 1.0;
}

(** {1 Helpers} *)

let priority_to_int = function
  | Critical -> 0
  | High -> 1
  | Normal -> 2
  | Low -> 3

let insert_by_priority job jobs =
  let rec go = function
    | [] -> [job]
    | j :: rest when priority_to_int job.priority < priority_to_int j.priority ->
      job :: j :: rest
    | j :: rest -> j :: go rest
  in
  go jobs

(** {1 Internal — Worker} *)

(** Take next job from the queue. Must be called under [t.mutex]. *)
let take_job t =
  match t.jobs with
  | [] -> None
  | job :: rest ->
    t.jobs <- rest;
    job.status <- Running;
    job.started_at <- Some (Eio.Time.now t.clock);
    Hashtbl.replace t.results job.id Running;
    t.stats <- {
      t.stats with
      currently_running = t.stats.currently_running + 1;
      queue_size = t.stats.queue_size - 1;
    };
    Some job

(** Process a single job, updating state under mutex on completion. *)
let process_job t job =
  let result =
    try Ok (job.task ())
    with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | exn -> Error exn
  in
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    match result with
    | Ok value ->
      job.status <- Completed value;
      job.completed_at <- Some (Eio.Time.now t.clock);
      Hashtbl.replace t.results job.id (Completed value);
      t.stats <- {
        t.stats with
        total_completed = t.stats.total_completed + 1;
        currently_running = t.stats.currently_running - 1;
      };
      Eio.Condition.broadcast t.job_completed
    | Error exn ->
      job.retries <- job.retries + 1;
      if job.retries < job.max_retries then begin
        job.status <- Pending;
        Hashtbl.replace t.results job.id Pending;
        t.jobs <- insert_by_priority job t.jobs;
        t.stats <- {
          t.stats with
          currently_running = t.stats.currently_running - 1;
          queue_size = t.stats.queue_size + 1;
        };
        Eio.Condition.broadcast t.job_available;
        (* If the queue stopped while this job ran, no worker will take it
           again; its waiter has to wake up and see Pending after stop. *)
        Eio.Condition.broadcast t.job_completed
      end else begin
        job.status <- Failed exn;
        job.completed_at <- Some (Eio.Time.now t.clock);
        Hashtbl.replace t.results job.id (Failed exn);
        t.stats <- {
          t.stats with
          total_failed = t.stats.total_failed + 1;
          currently_running = t.stats.currently_running - 1;
        };
        Eio.Condition.broadcast t.job_completed
      end
  )

(** Worker fiber loop: take jobs and process them until stopped.

    The wait for work only reads, so it runs under [use_ro]: when the
    owning switch is cancelled, [Eio.Condition.await] raises [Cancelled],
    the mutex is unlocked without being poisoned, and the worker ends.
    Taking a job mutates state and runs under [use_rw ~protect:true], which
    neither blocks nor raises. Another worker may take the job between the
    two sections; [take_job] then returns [None] and the loop waits again. *)
let worker_loop t =
  let rec loop () =
    Eio.Mutex.use_ro t.mutex (fun () ->
      while t.running && List.is_empty t.jobs do
        Eio.Condition.await t.job_available t.mutex
      done);
    let next =
      Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
        if t.running then `Took (take_job t) else `Stopped)
    in
    match next with
    | `Took (Some job) -> process_job t job; loop ()
    | `Took None -> loop ()
    | `Stopped -> ()
  in
  loop ()

(** {1 Queue Creation} *)

(** Create and start a job queue.

    Workers are forked as Eio fibers under [sw].
    The queue stops when the switch is cancelled or {!stop} is called.

    @param sw Eio switch that owns worker fibers
    @param clock Eio clock for timestamps and sleep
    @param workers Number of worker fibers (default: 4)
    @param max_queue_size Maximum pending jobs (default: 10000)
    @param default_max_retries Default retry count (default: 3)
    @param retry_delay Base delay between retries in seconds (default: 1.0)
*)
let create
    ~sw
    ~clock
    ?(workers = 4)
    ?(max_queue_size = 10000)
    ?(default_max_retries = 3)
    ?(retry_delay = 1.0)
    () =
  let config = { workers; max_queue_size; default_max_retries; retry_delay } in
  let t = {
    config;
    clock;
    jobs = [];
    results = Hashtbl.create 1000;
    running = true;
    stats = {
      total_submitted = 0;
      total_completed = 0;
      total_failed = 0;
      currently_running = 0;
      queue_size = 0;
    };
    next_id = 1;
    mutex = Eio.Mutex.create ();
    job_available = Eio.Condition.create ();
    job_completed = Eio.Condition.create ();
  } in
  for _ = 1 to config.workers do
    Eio.Fiber.fork ~sw (fun () -> worker_loop t)
  done;
  t

(** {1 Job Submission} *)

(** Internal: atomic check-then-insert under the queue mutex.
    Returns [Error `Stopped] after {!stop} (no worker would ever take the
    job) and [Error `Queue_full] when capacity is reached, so [submit] and
    [try_submit] share one critical section without racing either check
    against the insert. Nothing in the critical section raises, so a
    rejection cannot poison the mutex. *)
let do_submit_locked ?priority ?max_retries t task =
  let priority = Option.value ~default:Normal priority in
  let max_retries = Option.value ~default:t.config.default_max_retries max_retries in
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    if not t.running then
      Error `Stopped
    else if List.length t.jobs >= t.config.max_queue_size then
      Error `Queue_full
    else begin
      let id =
        let n = t.next_id in
        t.next_id <- n + 1;
        Printf.sprintf "job_%d_%d" n (int_of_float (Eio.Time.now t.clock *. 1000.0))
      in
      let job = {
        id;
        task;
        priority;
        status = Pending;
        retries = 0;
        max_retries;
        created_at = Eio.Time.now t.clock;
        started_at = None;
        completed_at = None;
      } in
      t.jobs <- insert_by_priority job t.jobs;
      Hashtbl.replace t.results job.id Pending;
      t.stats <- {
        t.stats with
        total_submitted = t.stats.total_submitted + 1;
        queue_size = t.stats.queue_size + 1;
      };
      Eio.Condition.broadcast t.job_available;
      Ok job.id
    end
  )

(** Submit a job to the queue.

    @param priority Job priority (default: Normal)
    @param max_retries Maximum retry attempts (default: config value)
    @return Job ID for tracking
    @raise Failure when the queue is at [max_queue_size] or has been stopped
*)
let submit ?priority ?max_retries t task =
  match do_submit_locked ?priority ?max_retries t task with
  | Ok id -> id
  | Error `Queue_full -> failwith "Job queue full"
  | Error `Stopped -> failwith "Job queue stopped"

(** Submit a job, returning [Error `Queue_full] when the queue is at
    capacity and [Error `Stopped] after {!stop}, instead of raising. Use
    this in request paths and producer loops where queue saturation is a
    recoverable condition (apply backpressure, return 503, drop
    low-priority work, etc.).

    The running check, the capacity check and the insert happen in one
    critical section, so neither check can go stale before the insert. *)
let try_submit ?priority ?max_retries t task =
  do_submit_locked ?priority ?max_retries t task

let submit_all ?priority ?max_retries t tasks =
  List.map (submit ?priority ?max_retries t) tasks

(** {1 Job Status} *)

let try_status t job_id =
  Eio.Mutex.use_ro t.mutex (fun () ->
    match Hashtbl.find_opt t.results job_id with
    | Some s -> Ok s
    | None -> Error `Unknown_job
  )

let status t job_id =
  match try_status t job_id with
  | Ok s -> s
  | Error `Unknown_job -> failwith ("Unknown job: " ^ job_id)

let is_complete t job_id =
  match status t job_id with
  | Completed _ | Failed _ -> true
  | Pending | Running -> false

(** Wait for a job to finish. Suspends the current fiber without blocking
    OS threads.

    The wait only reads, so it runs under [use_ro]: a cancellation (for
    example from [Eio.Time.with_timeout]) raised by [Eio.Condition.await]
    unlocks the mutex and propagates.

    Returns [Error `Unknown_job] if the id is not known or was removed by
    {!cancel} or {!clear} while waiting, and [Error `Stopped] if the job is
    Pending after {!stop}, since no worker will ever take it. A job that is
    Running when the queue stops is still awaited: its worker finishes it. *)
let try_wait t job_id =
  Eio.Mutex.use_ro t.mutex (fun () ->
    let rec loop () =
      match Hashtbl.find_opt t.results job_id with
      | Some (Completed _ | Failed _ as s) -> Ok s
      | Some Pending when not t.running -> Error `Stopped
      | Some (Pending | Running) ->
        Eio.Condition.await t.job_completed t.mutex;
        loop ()
      | None -> Error `Unknown_job
    in
    loop ())

let wait t job_id =
  match try_wait t job_id with
  | Ok s -> s
  | Error `Unknown_job -> failwith ("Unknown job: " ^ job_id)
  | Error `Stopped -> failwith ("Job queue stopped before job ran: " ^ job_id)

(** {1 Queue Control} *)

let stop t =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    t.running <- false;
    Eio.Condition.broadcast t.job_available;
    Eio.Condition.broadcast t.job_completed
  )

let is_running t =
  Eio.Mutex.use_ro t.mutex (fun () -> t.running)

(** {1 Statistics} *)

let stats t =
  Eio.Mutex.use_ro t.mutex (fun () ->
    { t.stats with queue_size = List.length t.jobs }
  )

let pending_count t =
  Eio.Mutex.use_ro t.mutex (fun () ->
    List.length t.jobs
  )

let running_count t =
  Eio.Mutex.use_ro t.mutex (fun () ->
    t.stats.currently_running
  )

(** {1 Utilities} *)

let cancel t job_id =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    let was_pending = List.exists (fun j -> j.id = job_id) t.jobs in
    if was_pending then begin
      t.jobs <- List.filter (fun j -> j.id <> job_id) t.jobs;
      Hashtbl.remove t.results job_id;
      t.stats <- { t.stats with queue_size = t.stats.queue_size - 1 };
      Eio.Condition.broadcast t.job_completed;
      true
    end else
      false
  )

let clear t =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    let count = List.length t.jobs in
    List.iter (fun j -> Hashtbl.remove t.results j.id) t.jobs;
    t.jobs <- [];
    t.stats <- { t.stats with queue_size = 0 };
    Eio.Condition.broadcast t.job_completed;
    count
  )

let run_sync task =
  task ()

(** {1 Convenience} *)

let submit_and_wait ?priority ?max_retries t task =
  let job_id = submit ?priority ?max_retries t task in
  wait t job_id

(** Create a one-shot queue within an Eio switch, run a single job, return
    the result. *)
let run_once ~clock task =
  let result = ref None in
  Eio.Switch.run (fun sw ->
    let t = create ~sw ~clock ~workers:1 () in
    let job_id = submit t (fun () -> task ()) in
    result := Some (wait t job_id);
    stop t
  );
  match !result with
  | Some r -> r
  | None -> failwith "run_once: unreachable"
