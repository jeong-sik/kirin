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

(* The system does not give endless threads, and when it gives none, Eio ends the whole event
   loop. So a disk that hangs must not get one more for each request. A disk that answers has
   enough with these: each call is over in a moment. *)
let most_at_once = 64
let places = Eio.Semaphore.make most_at_once

let in_thread f =
  match Eio.Fiber.check () with
  (* Without an event loop nobody can wait in line. [acquire] would notice that too late: it
     has counted this call before it raises, and the count would stay wrong. *)
  | exception Effect.Unhandled _ -> f ()
  | () ->
    Eio.Semaphore.acquire places;
    (* A thread that hangs keeps its place, also when nobody waits for its result any more. *)
    Fun.protect (fun () -> in_extra_thread f) ~finally:(fun () -> Eio.Semaphore.release places)
