(* A disk that does not answer: whoever reads a pipe waits until somebody has opened the other
   end and closed it again. *)

module Fs_compat = Kirin.Fs_compat

(* As many calls have a thread at the same time, says fs_compat.mli. *)
let places = 64

(* The other end of a pipe. It cannot be opened before a thread has begun to read the pipe. *)
let rec other_end pipe =
  match Unix.openfile pipe [ O_WRONLY; O_NONBLOCK; O_CLOEXEC ] 0 with
  | fd -> fd
  | exception Unix.Unix_error (ENXIO, _, _) ->
    Eio.Fiber.yield ();
    other_end pipe

(* Somebody cancels [f] at once. If it waits in line, it never runs then. If it has a thread, it
   goes on to its end. *)
let waits_in_line f =
  let has_run = ref false in
  Eio.Fiber.first (fun () -> ignore (f ()); has_run := true) ignore;
  not !has_run

(* [f answer], while as many calls hang as there are places. [answer ()] ends one of them, and
   the others end after [f]. If somebody waits for ever, the alarm ends the program. *)
let while_it_hangs f =
  ignore (Unix.alarm 60 : int);
  Fun.protect ~finally:(fun () -> ignore (Unix.alarm 0 : int)) @@ fun () ->
  Temp_files.with_files [] @@ fun dir ->
  Eio.Switch.run @@ fun sw ->
  let calls = Queue.create () in
  let hang number =
    let pipe = Filename.concat dir (string_of_int number) in
    Unix.mkfifo pipe 0o600;
    Eio.Fiber.fork ~sw (fun () -> ignore (Fs_compat.load pipe : string));
    Queue.add (other_end pipe) calls
  in
  let answer () = Unix.close (Queue.take calls) in
  Fun.protect ~finally:(fun () -> Queue.iter Unix.close calls) @@ fun () ->
  for number = 1 to places do hang number done;
  f answer
