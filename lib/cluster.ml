exception Crash_loop of { worker : int; crashes : int }

let default_min_restart_interval = 1.
let default_max_consecutive_crashes = 10
let default_grace = 15.

(* The decisions *)

(* The clock of the machine can be moved back. *)
let elapsed_since ~last_spawn ~now = Float.max 0. (now -. last_spawn)

let compute_backoff_delay ~last_spawn ~now ~min_restart_interval =
  Float.max 0. (min_restart_interval -. elapsed_since ~last_spawn ~now)

let should_give_up ~recent_crashes ~max_consecutive_crashes =
  recent_crashes >= max_consecutive_crashes

let next_recent_crashes ~last_spawn ~now ~min_restart_interval ~recent_crashes =
  if elapsed_since ~last_spawn ~now >= min_restart_interval then 0 else recent_crashes + 1

(* The signals *)

type asked =
  | Nothing
  | To_stop of { by_sigint : bool }
  | To_stop_now  (* somebody has pressed Ctrl-C twice *)

let next_wish signal asked =
  let by_sigint = signal = Sys.sigint in
  match asked with
  | Nothing -> To_stop { by_sigint }
  | To_stop { by_sigint = true } when by_sigint -> To_stop_now
  | To_stop before -> To_stop { by_sigint = before.by_sigint || by_sigint }
  | To_stop_now -> To_stop_now

(* The status of a worker that returned, and of one that raised. *)
let returned = 0
let raised = 1

(* [fn ~let_go asked], where [asked ()] is what the signals have asked for so
   far. A worker, which is a copy of the master, calls [let_go] to have the
   signals as they were. *)
let with_signals fn =
  let asked = ref Nothing in
  let note signal = asked := next_wish signal !asked in
  let before =
    [
      (Sys.sigterm, Sys.signal Sys.sigterm (Signal_handle note));
      (Sys.sigint, Sys.signal Sys.sigint (Signal_handle note));
      (* If it were ignored, the system would not keep the status of a worker. *)
      (Sys.sigchld, Sys.signal Sys.sigchld Signal_default);
    ]
  in
  let restore () = List.iter (fun (signal, behaviour) -> Sys.set_signal signal behaviour) before in
  let let_go () =
    restore ();
    (* One that came for the worker until now has only been noted. *)
    if !asked <> Nothing then Unix._exit returned
  in
  Fun.protect ~finally:restore (fun () -> fn ~let_go (fun () -> !asked))

(* The workers *)

(* The child has a copy of the stack of its parent. If anything came back from
   here it would go on as a second master, so every way ends in [_exit]. That
   also leaves out the [at_exit] functions, which are the parent's. *)
let run_child ~id ~let_go entry_point =
  let status =
    match
      let_go ();
      ignore (Log_writer.start () : unit -> unit);
      Logger.info "Worker %d has the process id %d" id (Unix.getpid ());
      entry_point ()
    with
    | () -> returned
    | exception exn -> (
        match Logger.error "Worker %d raised %s" id (Printexc.to_string exn) with
        | () -> raised
        | exception _ -> raised)
  in
  Log_writer.flush ();
  (match flush_all () with () -> () | exception Sys_error _ -> ());
  Unix._exit status

(* The master looks at its workers and at the signals this often, instead of
   waiting for either: a signal that comes just before a system call begins to
   wait does not interrupt it. Times are counted in looks, a clock that nobody
   can move. *)
let look_again_after = 0.05

let looks seconds = seconds /. look_again_after

type state =
  | Running of int  (* its process id *)
  | Waiting of float  (* for so many looks *)

type worker = {
  id : int;
  mutable state : state;
  mutable started : float;
  mutable recent_crashes : int;
}

let spawn worker ~let_go ~min_restart_interval entry_point =
  (* What is still in a buffer would be written by both. *)
  flush_all ();
  worker.started <- Unix.gettimeofday ();
  match Unix.fork () with
  | 0 -> run_child ~id:worker.id ~let_go entry_point
  | pid -> worker.state <- Running pid
  (* There is no room for a process now. That can change. *)
  | exception Unix.Unix_error (((EAGAIN | ENOMEM) as error), "fork", _) ->
    Logger.warn "Worker %d cannot be started: %s" worker.id (Unix.error_message error);
    worker.state <- Waiting (looks min_restart_interval)

(* Those that end a program that has no handler for them. *)
let signal_names =
  [
    (Sys.sigabrt, "SIGABRT"); (Sys.sigalrm, "SIGALRM"); (Sys.sigbus, "SIGBUS");
    (Sys.sigfpe, "SIGFPE"); (Sys.sighup, "SIGHUP"); (Sys.sigill, "SIGILL");
    (Sys.sigint, "SIGINT"); (Sys.sigkill, "SIGKILL"); (Sys.sigpipe, "SIGPIPE");
    (Sys.sigquit, "SIGQUIT"); (Sys.sigsegv, "SIGSEGV"); (Sys.sigsys, "SIGSYS");
    (Sys.sigterm, "SIGTERM"); (Sys.sigtrap, "SIGTRAP"); (Sys.sigusr1, "SIGUSR1");
    (Sys.sigusr2, "SIGUSR2"); (Sys.sigxcpu, "SIGXCPU"); (Sys.sigxfsz, "SIGXFSZ");
  ]

let describe : Unix.process_status -> string = function
  | WEXITED status -> Printf.sprintf "with the status %d" status
  | WSIGNALED signal | WSTOPPED signal -> (
      match List.assoc_opt signal signal_names with
      | Some name -> "by " ^ name
      | None -> Printf.sprintf "by the signal %d" signal)

let ended worker status ~min_restart_interval ~max_consecutive_crashes =
  let now = Unix.gettimeofday () and last_spawn = worker.started in
  worker.recent_crashes <-
    next_recent_crashes ~last_spawn ~now ~min_restart_interval
      ~recent_crashes:worker.recent_crashes;
  worker.state <- Waiting (looks (compute_backoff_delay ~last_spawn ~now ~min_restart_interval));
  Logger.warn "Worker %d has ended %s" worker.id (describe status);
  if should_give_up ~recent_crashes:worker.recent_crashes ~max_consecutive_crashes then
    raise (Crash_loop { worker = worker.id; crashes = worker.recent_crashes })

(* The status of a child that has ended. *)
let rec status_of ?(flags = [ Unix.WNOHANG ]) pid =
  match Unix.waitpid flags pid with
  | 0, _ -> None
  | _, status -> Some status
  | exception Unix.Unix_error (EINTR, _, _) -> status_of ~flags pid

let kill pid signal =
  match Unix.kill pid signal with
  | () -> ()
  | exception Unix.Unix_error (ESRCH, _, _) -> ()

let stop_workers workers ~grace ~asked ~pause =
  let running () =
    List.filter
      (fun worker ->
        match worker.state with
        | Waiting _ -> false
        | Running pid -> (
            match status_of pid with
            | None -> true
            | Some _ ->
              worker.state <- Waiting infinity;
              false))
      workers
  in
  let tell signal =
    List.iter (fun w -> match w.state with Running pid -> kill pid signal | Waiting _ -> ())
  in
  let rec wait looks_left =
    match running () with
    | [] -> ()
    | left when looks_left <= 0. || asked () = To_stop_now ->
      tell Sys.sigkill left;
      Logger.warn "Killing %d workers that have not ended" (List.length left);
      List.iter
        (fun w ->
          match w.state with
          | Running pid -> ignore (status_of ~flags:[] pid : Unix.process_status option)
          | Waiting _ -> ())
        left
    | _ :: _ ->
      pause ();
      wait (looks_left -. 1.)
  in
  match running () with
  | [] -> ()
  | left ->
    tell Sys.sigterm left;
    Logger.info "Stopping %d workers" (List.length left);
    wait (looks grace)

let start ?(workers = 0) ?(min_restart_interval = default_min_restart_interval)
    ?(max_consecutive_crashes = default_max_consecutive_crashes) ?(grace = default_grace)
    entry_point =
  let refuse_if wrong what = if wrong then invalid_arg ("Kirin.Cluster.start: " ^ what) in
  refuse_if (workers < 0) "workers < 0";
  refuse_if
    (not (Float.is_finite min_restart_interval && min_restart_interval > 0.))
    "min_restart_interval is not finite and positive";
  refuse_if (max_consecutive_crashes < 1) "max_consecutive_crashes < 1";
  refuse_if (not (grace >= 0.)) "grace < 0";
  let count = if workers > 0 then workers else Domain.recommended_domain_count () in
  let workers =
    List.init count (fun i ->
      { id = i + 1; state = Waiting 0.; started = 0.; recent_crashes = 0 })
  in
  with_signals @@ fun ~let_go asked ->
  (* Neither SIGTERM nor a worker that has ended waits for whoever reads the log. *)
  Log_writer.in_steps @@ fun write_log ->
  let pause () =
    write_log ();
    Unix.sleepf look_again_after
  in
  let look worker =
    match worker.state with
    | Running pid ->
      Option.iter
        (ended worker ~min_restart_interval ~max_consecutive_crashes)
        (status_of pid)
    | Waiting left when left > 0. -> worker.state <- Waiting (left -. 1.)
    | Waiting _ -> spawn worker ~let_go ~min_restart_interval entry_point
  in
  let rec supervise () =
    match asked () with
    | To_stop _ | To_stop_now -> ()
    | Nothing ->
      List.iter look workers;
      pause ();
      supervise ()
  in
  (* Whatever ends the master, its workers do not keep the port. *)
  Fun.protect supervise ~finally:(fun () -> stop_workers workers ~grace ~asked ~pause)
