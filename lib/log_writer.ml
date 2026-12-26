(* Linux writes so many bytes into a pipe at once, or none. So the lines of several
   processes do not get mixed up. *)
let chunk = 4096

(* About 50,000 lines. *)
let max_waiting = 8 * 1024 * 1024

let look_again_after = 0.01

(* So many times without any progress are a second. *)
let patience = 100

type missing = {
  lines : int;
  channel : out_channel;
  say : int -> string;
}

(* All but [progress] is read and changed under [lock]. *)
type t = {
  pid : int;
  lock : Mutex.t;
  changed : Condition.t;
  waiting : (out_channel * string) Queue.t;
  mutable size : int;  (* the bytes that are not written yet *)
  mutable missing : missing option;  (* what had no room behind [waiting] *)
  mutable threads : int;
  mutable is_writing : bool;
  mutable lost : int;
  progress : int Atomic.t;
}

let create () =
  {
    pid = Unix.getpid ();
    lock = Mutex.create ();
    changed = Condition.create ();
    waiting = Queue.create ();
    size = 0;
    missing = None;
    threads = 0;
    is_writing = false;
    lost = 0;
    progress = Atomic.make 0;
  }

let of_process = Atomic.make (create ())

(* After a fork, the lines that wait here belong to the parent, the lock may be taken
   for ever, and there is no thread. *)
let rec current () =
  let t = Atomic.get of_process in
  if t.pid = Unix.getpid () then t
  else begin
    ignore (Atomic.compare_and_set of_process t (create ()) : bool);
    current ()
  end

let lost () =
  let t = current () in
  Mutex.protect t.lock (fun () -> t.lost)

let lose_one () =
  let t = current () in
  Mutex.protect t.lock (fun () -> t.lost <- t.lost + 1)

(* -- Writing ---------------------------------------------------------------- *)

(* Not through the buffer of the channel: it would keep what cannot be written, and
   try it again with each line that follows. *)
let rec send t channel text at =
  if at < String.length text then
    let rest = String.length text - at in
    match Unix.single_write_substring (Unix.descr_of_out_channel channel) text at rest with
    | written ->
      Atomic.incr t.progress;
      send t channel text (at + written)
    | exception Unix.Unix_error (EINTR, _, _) -> send t channel text at
    (* Somebody who has the same terminal or pipe has made it non-blocking. *)
    | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) ->
      Thread.delay look_again_after;
      send t channel text at

let is_sent t channel text =
  match send t channel text 0 with
  | () -> true
  (* [Sys_error]: the program has closed the channel. *)
  | exception (Unix.Unix_error _ | Sys_error _) -> false

(* As many lines as fit into a chunk, and at least one. *)
let send_next t lines =
  let channel, first = Queue.take lines in
  let text = Buffer.create chunk in
  Buffer.add_string text first;
  let rec add_more count =
    match Queue.peek_opt lines with
    | Some (same, line)
      when same == channel && Buffer.length text + String.length line <= chunk ->
      ignore (Queue.take lines : out_channel * string);
      Buffer.add_string text line;
      add_more (count + 1)
    | Some _ | None -> count
  in
  let count = add_more 1 in
  let is_sent = is_sent t channel (Buffer.contents text) in
  Mutex.protect t.lock (fun () ->
    t.size <- t.size - Buffer.length text;
    if not is_sent then t.lost <- t.lost + count)

let is_empty t = Queue.is_empty t.waiting && Option.is_none t.missing

(* Everything that waits, unless somebody is writing. *)
let take t =
  if t.is_writing || is_empty t then None
  else begin
    let lines = Queue.create () and missing = t.missing in
    Queue.transfer t.waiting lines;
    t.missing <- None;
    t.is_writing <- true;
    Some (lines, missing)
  end

(* One after the other, so that the lines keep their order. *)
let rec write_all t =
  match Mutex.protect t.lock (fun () -> take t) with
  | None -> ()
  | Some (lines, missing) ->
    let is_over () =
      Mutex.protect t.lock (fun () ->
        t.is_writing <- false;
        Condition.broadcast t.changed)
    in
    Fun.protect ~finally:is_over (fun () ->
      while not (Queue.is_empty lines) do send_next t lines done;
      Option.iter
        (fun { lines; channel; say } -> ignore (is_sent t channel (say lines) : bool))
        missing);
    write_all t

let write channel line ~missing =
  let t = current () in
  let add () =
    (match t.missing with
     | None when t.size + String.length line <= max_waiting ->
       Queue.add (channel, line) t.waiting;
       t.size <- t.size + String.length line
     | None ->
       t.missing <- Some { lines = 1; channel; say = missing };
       t.lost <- t.lost + 1
     | Some before ->
       t.missing <- Some { before with lines = before.lines + 1 };
       t.lost <- t.lost + 1);
    Condition.signal t.changed;
    (t.size, t.threads > 0)
  in
  let size, has_thread = Mutex.protect t.lock add in
  if not has_thread then write_all t
  (* The threads of a domain take turns. When this one is always busy, the runtime
     gives a turn to the others every 50 ms, which is not enough for many lines. *)
  else if size >= chunk then Thread.yield ()

let flush () =
  let t = current () in
  let is_done () = Mutex.protect t.lock (fun () -> is_empty t && not t.is_writing) in
  let rec wait seen looks =
    if looks > 0 && not (is_done ()) then begin
      Thread.delay look_again_after;
      let progress = Atomic.get t.progress in
      wait progress (if progress = seen then looks - 1 else patience)
    end
  in
  wait (Atomic.get t.progress) patience

let () = at_exit flush

(* -- The thread ------------------------------------------------------------- *)

(* The handlers of signals are for the threads of the program. One that raises, as
   that of [Sys.catch_break] does, would end this thread and nothing else. *)
let not_for_the_writer =
  Sys.[ sigint; sigterm; sighup; sigquit; sigchld; sigalrm; sigusr1; sigusr2 ]

(* What waits when it is over is still written. *)
let rec work t is_over =
  let can_write () = not (t.is_writing || is_empty t) in
  let goes_on =
    Mutex.protect t.lock (fun () ->
      while not (can_write () || !is_over) do Condition.wait t.changed t.lock done;
      can_write ())
  in
  if goes_on then begin
    write_all t;
    work t is_over
  end

(* A thread begins with the mask of the one that makes it. If it changed its own, a
   signal could still come before that. *)
let thread_without_signals run =
  let mask = Thread.sigmask Unix.SIG_BLOCK not_for_the_writer in
  let thread = try Ok (Thread.create run ()) with exn -> Error exn in
  ignore (Thread.sigmask Unix.SIG_SETMASK mask : int list);
  match thread with
  | Ok (_ : Thread.t) -> ()
  | Error exn -> raise exn

let start () =
  let t = current () and is_over = ref false in
  thread_without_signals (fun () -> work t is_over);
  Mutex.protect t.lock (fun () -> t.threads <- t.threads + 1);
  fun () ->
    flush ();
    (* Nobody waits for the thread: it may never get rid of its line. *)
    Mutex.protect t.lock (fun () ->
      is_over := true;
      t.threads <- t.threads - 1;
      Condition.broadcast t.changed)
