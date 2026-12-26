type part = {
  within : float;
  cleanup : float option;
}

(* The parts change under [lock], and so do the handlers. [on_signal] only reads,
   because it cannot wait for a lock. *)
let lock = Mutex.create ()
let parts : part list Atomic.t = Atomic.make []
let signalled = Atomic.make false
let interrupts = Atomic.make 0
let came = Eio.Condition.create ()

let has_come () = Atomic.get signalled

(* What the signals did before. It is empty when they do that now. *)
let before : (int * Sys.signal_behavior) list ref = ref []
let before_alarm : Sys.signal_behavior option Atomic.t = Atomic.make None

(* The longest [cleanup] of the parts that have stopped after the signal. *)
let cleanup = ref 0.

(* The status that a shell has for a program that a signal has ended: 128 and the
   number of the signal. *)
let ended_by_sigint = 130
let ended_by_sigalrm = 142

(* Three years. macOS has no longer alarms. *)
let longest_alarm = 1e8
let no_alarm = 0.

let set_alarm seconds =
  let it_value = if seconds < longest_alarm then seconds else no_alarm in
  ignore (Unix.setitimer ITIMER_REAL { it_interval = 0.; it_value } : Unix.interval_timer_status)

(* Without a handler, SIGALRM ends a program in which nothing works any more. But
   the first process of a container does not get a signal without one. *)
let end_after seconds =
  let behaviour =
    if Unix.getpid () = 1 then Sys.Signal_handle (fun _ -> Unix._exit ended_by_sigalrm)
    else Signal_default
  in
  let replaced = Sys.signal Sys.sigalrm behaviour in
  ignore (Atomic.compare_and_set before_alarm None (Some replaced) : bool);
  set_alarm seconds

(* This runs in the middle of anything, in any domain. Of Eio it may call
   [Condition.broadcast] and nothing else. *)
let on_signal signal =
  if signal = Sys.sigint && Atomic.fetch_and_add interrupts 1 > 0 then Unix._exit ended_by_sigint;
  if not (Atomic.exchange signalled true) then begin
    let needed = List.fold_left (fun most part -> Float.max most part.within) 0. (Atomic.get parts) in
    end_after needed;
    Eio.Condition.broadcast came
  end

let register ~within ?cleanup () =
  let part = { within; cleanup } in
  Mutex.protect lock (fun () ->
    Atomic.set parts (part :: Atomic.get parts);
    if !before = [] then
      before :=
        List.map
          (fun signal -> (signal, Sys.signal signal (Signal_handle on_signal)))
          [ Sys.sigterm; Sys.sigint ]);
  part

let give_back () =
  List.iter (fun (signal, behaviour) -> Sys.set_signal signal behaviour) !before;
  before := []

let unregister part =
  Mutex.protect lock (fun () ->
    let left = List.filter (fun other -> other != part) (Atomic.get parts) in
    Atomic.set parts left;
    if left = [] && not (has_come ()) then give_back ();
    (* It may have come only now. *)
    if has_come () then begin
      Option.iter (fun seconds -> cleanup := Float.max !cleanup seconds) part.cleanup;
      if left = [] && !cleanup > 0. then end_after !cleanup
    end)

let go_on () =
  Mutex.protect lock (fun () ->
    if Atomic.get parts = [] then begin
      give_back ();
      Atomic.set signalled false;
      Atomic.set interrupts 0;
      cleanup := 0.;
      Option.iter
        (fun behaviour ->
          set_alarm no_alarm;
          Sys.set_signal Sys.sigalrm behaviour)
        (Atomic.exchange before_alarm None)
    end)

(* A signal does not wake a domain that is about to fall asleep
   (https://github.com/ocaml/ocaml/issues/13189). So this wakes up by itself. *)
let look_again_after = 1.

let rec await () =
  let look () = if has_come () then Some () else None in
  if not (has_come ()) then begin
    Eio.Fiber.first
      (fun () -> Eio.Condition.loop_no_mutex came look)
      (fun () -> Eio_unix.sleep look_again_after);
    await ()
  end
