(* Linux writes so many bytes into a pipe at once, or none. So the lines of several
   processes do not get mixed up. *)
let chunk = 4096

(* For who must not wait: a pipe that has room at all has it for so many bytes. This is the
   least that POSIX allows for PIPE_BUF, and what macOS has. A line that is longer can get
   mixed up with others then. *)
let small_chunk = 512

(* For each channel. These are about 50,000 lines. *)
let max_waiting = 8 * 1024 * 1024

let look_again_after = 0.01

(* So many looks without any progress are a second. *)
let patience = 100

(* The logger has a channel for errors and one for everything else. When nobody reads one
   of them, a thread is left for the other one. *)
let threads = 2

(* So long rests a thread that has written, and finds all lines that have come meanwhile.
   To wake it for every line takes more time than to make the line: it shares its domain
   with the event loop, and one of them has to stop for the other. A line that comes after a
   quiet time does not wait. *)
let rest = 0.005

type missing = { lines : int; say : int -> string }

(* Lines on their way out. An exception can come from outside in the middle of that, such
   as [Sys.Break]. The next one who writes goes on where that was. *)
type text = {
  bytes : string;
  ends : int list;  (* where the lines end *)
  mutable sent : int;
}

(* What there is for one channel. *)
type queue = {
  channel : out_channel;
  waiting : string Queue.t;
  mutable size : int;  (* the bytes in [waiting] *)
  mutable missing : missing option;  (* what had no room behind [waiting] *)
  mutable is_writing : bool;
  (* As long as somebody writes, the rest is for nobody else, and needs no lock. *)
  mutable text : text option;
  mutable is_torn : bool;  (* a part of a line is out, and the channel has refused the rest *)
}

(* What changes changes under [lock], here and in the queues. *)
type t = {
  pid : int;
  lock : Mutex.t;
  changed : Condition.t;
  mutable queues : queue list;  (* of the channels that there is something for *)
  mutable starts : int;  (* those of [start] that are not over *)
  mutable is_in_steps : bool;
  lost : int Atomic.t;
  progress : int Atomic.t;
}

let create () =
  {
    pid = Unix.getpid ();
    lock = Mutex.create ();
    changed = Condition.create ();
    queues = [];
    starts = 0;
    is_in_steps = false;
    lost = Atomic.make 0;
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

let lose t lines = ignore (Atomic.fetch_and_add t.lost lines : int)
let lose_one () = lose (current ()) 1
let lost () = Atomic.get (current ()).lost

(* -- Queues ----------------------------------------------------------------- *)

let queue_for t channel =
  match List.find_opt (fun queue -> queue.channel == channel) t.queues with
  | Some queue -> queue
  | None ->
    let queue =
      { channel; waiting = Queue.create (); size = 0; missing = None; is_writing = false;
        text = None; is_torn = false }
    in
    t.queues <- queue :: t.queues;
    queue

let is_empty queue =
  Queue.is_empty queue.waiting && Option.is_none queue.missing && Option.is_none queue.text

let is_done queue = not queue.is_writing && is_empty queue
let can_write queue = not queue.is_writing && not (is_empty queue)

let add t queue line ~missing =
  let before = queue.missing in
  if queue.size + String.length line > max_waiting then begin
    let { lines; say } = Option.value before ~default:{ lines = 0; say = missing } in
    queue.missing <- Some { lines = lines + 1; say };
    lose t 1
  end
  else begin
    (* There is room again. In front of the line stands how many had none. *)
    let line = match before with Some { lines; say } -> say lines ^ line | None -> line in
    queue.missing <- None;
    Queue.add line queue.waiting;
    queue.size <- queue.size + String.length line
  end

(* As many lines as fit into [most] bytes, and at least one. When there are no more, how
   many are missing at the end. *)
let next_text queue ~most =
  let bytes = Buffer.create most in
  if queue.is_torn then Buffer.add_char bytes '\n';
  let rec add_lines ends =
    match Queue.peek_opt queue.waiting with
    | Some line when ends = [] || Buffer.length bytes + String.length line <= most ->
      ignore (Queue.take queue.waiting : string);
      queue.size <- queue.size - String.length line;
      Buffer.add_string bytes line;
      add_lines (Buffer.length bytes :: ends)
    | Some _ | None -> ends
  in
  let text ends = Some { bytes = Buffer.contents bytes; ends; sent = 0 } in
  match add_lines [], queue.missing with
  | [], None -> None
  | [], Some { lines; say } ->
    queue.missing <- None;
    Buffer.add_string bytes (say lines);
    text []
  | ends, (Some _ | None) -> text ends

(* Nothing more of it is written: it is out, or the channel has refused the rest. *)
let end_text t queue { bytes; ends; sent } =
  lose t (List.length (List.filter (fun its_end -> its_end > sent) ends));
  if sent > 0 then queue.is_torn <- bytes.[sent - 1] <> '\n';
  queue.text <- None

(* -- Writing ---------------------------------------------------------------- *)

type how =
  | Waiting  (* for whoever reads the channel *)
  | At_once  (* only what there is room for *)

let in_one_piece = function Waiting -> chunk | At_once -> small_chunk

(* When the channel is closed, or its number is too high for [select], only writing can
   tell. *)
let has_room channel =
  match Unix.select [] [ Unix.descr_of_out_channel channel ] [] 0. with
  | _, room, _ -> room <> []
  | exception Unix.Unix_error (EINTR, _, _) -> false
  | exception (Unix.Unix_error _ | Sys_error _) -> true

(* Not through the buffer of the channel: it would keep what cannot be written, and
   try it again with each line that follows. *)
let send t channel text how =
  let size = Int.min (String.length text.bytes - text.sent) (in_one_piece how) in
  match
    Unix.single_write_substring (Unix.descr_of_out_channel channel) text.bytes text.sent size
  with
  | written ->
    text.sent <- text.sent + written;
    Atomic.incr t.progress
  | exception Unix.Unix_error (EINTR, _, _) -> ()
  (* Somebody who has the same terminal or pipe has made it non-blocking. *)
  | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) -> Thread.delay look_again_after

(* Whether nothing is left. *)
let rec write_texts t queue how =
  if Option.is_none queue.text then
    Mutex.protect t.lock (fun () -> queue.text <- next_text queue ~most:(in_one_piece how));
  match queue.text with
  | None -> true
  | Some text when text.sent = String.length text.bytes ->
    end_text t queue text;
    write_texts t queue how
  | Some text when how = Waiting || has_room queue.channel ->
    (* [Sys_error]: the program has closed the channel. *)
    (try send t queue.channel text how
     with Unix.Unix_error _ | Sys_error _ -> end_text t queue text);
    write_texts t queue how
  | Some _ -> false

(* What there is in [queue], unless somebody is writing it. One after the other, so that
   the lines keep their order. *)
let rec write_all t queue how =
  let is_mine = ref false in
  let begins () =
    if can_write queue then begin
      queue.is_writing <- true;
      is_mine := true
    end
  in
  let ends () =
    queue.is_writing <- false;
    if can_write queue then Condition.signal t.changed
    (* A channel that the program has closed can go. *)
    else if not queue.is_torn then
      t.queues <- List.filter (fun other -> other != queue) t.queues
  in
  let nothing_is_left =
    Fun.protect
      (fun () ->
        Mutex.protect t.lock begins;
        !is_mine && write_texts t queue how)
      ~finally:(fun () -> if !is_mine then Mutex.protect t.lock ends)
  in
  (* But a line may have come just then, and have been left to this one. *)
  if nothing_is_left then write_all t queue how

let write channel line ~missing =
  let t = current () in
  let add () =
    let queue = queue_for t channel in
    let could_write = can_write queue in
    add t queue line ~missing;
    if can_write queue && not could_write then Condition.signal t.changed;
    (queue, queue.size, t.starts > 0 || t.is_in_steps)
  in
  match Mutex.protect t.lock add with
  | queue, _, false -> write_all t queue Waiting
  (* The threads of a domain take turns. When this one is always busy, the runtime
     gives a turn to the others every 50 ms, which is not enough for many lines. *)
  | _, size, true -> if size >= chunk then Thread.yield ()
  (* This thread has the lock already: a function of [Gc.finalise] can run in the middle
     of everything here. *)
  | exception Sys_error _ -> lose t 1

let write_what_has_room t =
  let queues = Mutex.protect t.lock (fun () -> t.queues) in
  List.iter (fun queue -> write_all t queue At_once) queues

let flush () =
  let t = current () in
  let rec wait seen looks =
    let are_done, has_threads =
      Mutex.protect t.lock (fun () -> (List.for_all is_done t.queues, t.starts > 0))
    in
    if looks > 0 && not are_done then begin
      if not has_threads then write_what_has_room t;
      Thread.delay look_again_after;
      let progress = Atomic.get t.progress in
      wait progress (if progress = seen then looks - 1 else patience)
    end
  in
  wait (Atomic.get t.progress) patience

(* [Sys_error] is as in [write]: the handler of a signal can call [exit] there as well. *)
let () = at_exit (fun () -> try flush () with Sys_error _ -> ())

(* -- Those who write for others --------------------------------------------- *)

(* The handlers of signals are for the threads of the program. One that raises, as
   that of [Sys.catch_break] does, would end this thread and nothing else. *)
let not_for_the_writer =
  Sys.[ sigint; sigterm; sighup; sigquit; sigchld; sigalrm; sigusr1; sigusr2 ]

(* What waits when it is over is still written. *)
let rec work t is_over =
  let next () = List.find_opt can_write t.queues in
  let queue =
    Mutex.protect t.lock (fun () ->
      while Option.is_none (next ()) && not !is_over do Condition.wait t.changed t.lock done;
      next ())
  in
  match queue with
  | None -> ()
  | Some queue ->
    write_all t queue Waiting;
    Thread.delay rest;
    work t is_over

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
  (* Nobody waits for the threads: one may never get rid of its line. *)
  let stop () =
    Mutex.protect t.lock (fun () ->
      is_over := true;
      t.starts <- t.starts - 1;
      Condition.broadcast t.changed)
  in
  Mutex.protect t.lock (fun () -> t.starts <- t.starts + 1);
  match
    for _ = 1 to threads do thread_without_signals (fun () -> work t is_over) done
  with
  | () -> stop
  | exception exn -> stop (); raise exn

let in_steps fn =
  let t = current () in
  let set is_in_steps = Mutex.protect t.lock (fun () -> t.is_in_steps <- is_in_steps) in
  let step () = write_what_has_room t in
  set true;
  Fun.protect (fun () -> fn step) ~finally:(fun () -> set false; step ())
