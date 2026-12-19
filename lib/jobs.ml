(** Kirin Background Jobs — Eio-native

    Job queue using Eio fibers for concurrent task processing.
    Workers run as lightweight fibers within a shared Eio switch.

    {b Features:}
    - Fiber-based worker pool (no OS threads)
    - Eio.Mutex for fiber-safe state access
    - Eio.Condition for non-blocking wait
    - Priority queues
    - Retry after a fixed delay ([retry_delay]); a job waiting for its
      retry does not hold a worker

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

(** A failed attempt waiting for its retry. *)
type retry = {
  not_before : float;  (** No worker takes the job before this clock time. *)
  last_error : exn;    (** The exception the failed attempt raised. *)
}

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
  mutable pending_retry : retry option;
      (** [Some] while the job sits in the queue after a failed attempt;
          [None] for a job that has not failed yet or is running. *)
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

(** [true] if a worker may take [job] at time [now]. *)
let is_ready ~now job =
  match job.pending_retry with
  | None -> true
  | Some r -> r.not_before <= now

(** The earliest [not_before] among jobs waiting for a retry. *)
let earliest_retry jobs =
  List.fold_left (fun earliest job ->
    match job.pending_retry, earliest with
    | None, _ -> earliest
    | Some r, None -> Some r.not_before
    | Some r, Some e -> Some (Float.min e r.not_before))
    None jobs

(** Take the highest-priority job that is ready to run. Must be called under
    [t.mutex]. *)
let take_job t =
  let now = Eio.Time.now t.clock in
  let rec split_first_ready skipped = function
    | [] -> None
    | job :: rest when is_ready ~now job ->
      Some (job, List.rev_append skipped rest)
    | job :: rest -> split_first_ready (job :: skipped) rest
  in
  match split_first_ready [] t.jobs with
  | None -> None
  | Some (job, rest) ->
    t.jobs <- rest;
    job.status <- Running;
    job.pending_retry <- None;
    job.started_at <- Some now;
    Hashtbl.replace t.results job.id Running;
    t.stats <- {
      t.stats with
      currently_running = t.stats.currently_running + 1;
      queue_size = t.stats.queue_size - 1;
    };
    Some job

(** Record [exn] as the job's final result. Must be called under [t.mutex]. *)
let record_failure t job exn =
  job.status <- Failed exn;
  job.pending_retry <- None;
  job.completed_at <- Some (Eio.Time.now t.clock);
  Hashtbl.replace t.results job.id (Failed exn);
  t.stats <- { t.stats with total_failed = t.stats.total_failed + 1 };
  Eio.Condition.broadcast t.job_completed

(** Put a failed job back in the queue as Pending. Workers skip it until
    [retry_delay] has passed, so the delay holds no worker and a healthy job
    behind it runs meanwhile. Must be called under [t.mutex]. *)
let schedule_retry t job exn =
  job.status <- Pending;
  job.pending_retry <- Some {
    not_before = Eio.Time.now t.clock +. t.config.retry_delay;
    last_error = exn;
  };
  Hashtbl.replace t.results job.id Pending;
  t.jobs <- insert_by_priority job t.jobs;
  t.stats <- { t.stats with queue_size = t.stats.queue_size + 1 };
  Eio.Condition.broadcast t.job_available

(** Process a single job and record its outcome under the mutex. A failure
    with retries left is scheduled for a retry, unless the queue has stopped:
    no worker would take the retry, so the failure is final. *)
let process_job t job =
  let result =
    try Ok (job.task ())
    with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | exn -> Error exn
  in
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    t.stats <- {
      t.stats with
      currently_running = t.stats.currently_running - 1;
    };
    match result with
    | Ok value ->
      job.status <- Completed value;
      job.completed_at <- Some (Eio.Time.now t.clock);
      Hashtbl.replace t.results job.id (Completed value);
      t.stats <- {
        t.stats with
        total_completed = t.stats.total_completed + 1;
      };
      Eio.Condition.broadcast t.job_completed
    | Error exn ->
      job.retries <- job.retries + 1;
      if job.retries < job.max_retries && t.running then
        schedule_retry t job exn
      else
        record_failure t job exn
  )

(** Suspend until a job is ready to run or the queue stops. Must be called
    under [t.mutex].

    When every queued job waits for a retry, the wait also ends at the
    earliest [not_before]. If that sleep wins, [Eio.Fiber.first] cancels the
    [Eio.Condition.await], which locks the mutex again before it returns. *)
let rec await_ready_job t =
  if t.running then begin
    let now = Eio.Time.now t.clock in
    if not (List.exists (is_ready ~now) t.jobs) then begin
      (match earliest_retry t.jobs with
       | None -> Eio.Condition.await t.job_available t.mutex
       | Some not_before ->
         Eio.Fiber.first
           (fun () -> Eio.Condition.await t.job_available t.mutex)
           (fun () -> Eio.Time.sleep_until t.clock not_before));
      await_ready_job t
    end
  end

(** Worker fiber loop: take jobs and process them until stopped.

    The wait only reads, so it runs under [use_ro]: when the owning switch
    is cancelled, the wait raises [Cancelled], the mutex is unlocked without
    being poisoned, and the worker ends. Taking a job mutates state and runs
    under [use_rw ~protect:true], which neither blocks nor raises. Another
    worker may take the job between the two sections; [take_job] then
    returns [None] and the loop waits again. *)
let worker_loop t =
  let rec loop () =
    Eio.Mutex.use_ro t.mutex (fun () -> await_ready_job t);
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
    @param retry_delay Fixed delay before each retry, in seconds (default:
      1.0). A job waiting for its retry stays Pending and holds no worker.
    @raise Invalid_argument if [retry_delay] is negative or not finite
*)
let create
    ~sw
    ~clock
    ?(workers = 4)
    ?(max_queue_size = 10000)
    ?(default_max_retries = 3)
    ?(retry_delay = 1.0)
    () =
  if not (Float.is_finite retry_delay && retry_delay >= 0.0) then
    invalid_arg "Jobs.create: retry_delay must be finite and >= 0";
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
        pending_retry = None;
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

(** Stop the queue. A job waiting for its retry has already failed once and
    no worker will retry it, so its last failure becomes its result. Jobs
    that never ran stay Pending. *)
let stop t =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    t.running <- false;
    let fail_waiting_retry job =
      match job.pending_retry with
      | Some r -> record_failure t job r.last_error; None
      | None -> Some job
    in
    t.jobs <- List.filter_map fail_waiting_retry t.jobs;
    t.stats <- { t.stats with queue_size = List.length t.jobs };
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
