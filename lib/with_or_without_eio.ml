let yield () = try Eio.Fiber.yield () with Effect.Unhandled _ -> ()
let is_cancelled () = try Eio.Fiber.is_cancelled () with Effect.Unhandled _ -> false

let in_extra_thread f =
  (* What [f] raises comes back as a value, so [Unhandled] says one thing only: nobody has
     threads here. There is no event loop, or it is the one of [Eio_mock]. *)
  let attempt () =
    match f () with
    | result -> Ok result
    | exception exn -> Error (exn, Printexc.get_raw_backtrace ())
  in
  let outcome =
    try Eio_unix.run_in_systhread ~label:"kirin" attempt with Effect.Unhandled _ -> attempt ()
  in
  match outcome with
  | Ok result -> result
  | Error (exn, backtrace) -> Printexc.raise_with_backtrace exn backtrace

let with_place places f =
  match Eio.Fiber.check () with
  (* Without an event loop nobody can wait in line. [acquire] would notice that too late: it
     has counted this call before it raises, and the count would stay wrong. *)
  | exception Effect.Unhandled _ -> f ()
  | () ->
    Eio.Semaphore.acquire places;
    (* A thread that hangs keeps its place, also when nobody waits for its result any more. *)
    Fun.protect (fun () -> in_extra_thread f) ~finally:(fun () -> Eio.Semaphore.release places)

(* The system does not give endless threads, and when it gives none, Eio ends the whole event
   loop. So a disk that hangs must not get one more for each request. A disk that answers has
   enough with these: each call is over in a moment. *)
let most_at_once = 64
let for_disks = Eio.Semaphore.make most_at_once
let in_thread f = with_place for_disks f

(* With more of them at the same time, none would be done earlier. *)
let for_computing = Eio.Semaphore.make (Domain.recommended_domain_count ())
let compute f = with_place for_computing f

(* -- Closing ------------------------------------------------------------------------ *)

(* A line as above would be wrong here. The request of a client that has left ends when its
   file is closed, and it counts until then: the server has room for so many requests and
   connections. Behind a disk that hangs they would all wait, and nobody else would get in.
   But a thread for each file would be threads without end, because there can be as many
   files as downloads. So there are as many threads as above, and when all of them are at
   work, a file is left to the first one that is done.

   With fewer of them, one disk that hangs would soon keep them all, and the files of another
   one, which answers, would stay open. *)
let threads = ref 0 (* that close files *)
let left_to_them : Unix.file_descr Queue.t = Queue.create ()
let lock = Mutex.create ()

(* What was read is right, whatever the disk says now. *)
let close_now fd = try Unix.close fd with Unix.Unix_error _ -> ()

let rec close_what_is_left () =
  let next () =
    let fd = Queue.take_opt left_to_them in
    (* Not later: somebody would leave a file to a thread that does not look any more. *)
    if Option.is_none fd then decr threads;
    fd
  in
  match Mutex.protect lock next with
  | None -> ()
  | Some fd -> close_now fd; close_what_is_left ()

let close fd =
  let gets_thread () =
    let is_free = !threads < most_at_once in
    if is_free then incr threads else Queue.add fd left_to_them;
    is_free
  in
  match Eio.Fiber.is_cancelled () with
  | exception Effect.Unhandled _ -> close_now fd
  | true | false ->
    if Mutex.protect lock gets_thread then
      (* A fiber that is cancelled gets none, unless it is protected. *)
      Eio.Cancel.protect (fun () ->
        in_extra_thread (fun () -> close_now fd; close_what_is_left ()))
