type place =
  | Server
  | Owner

let have_stopped = function
  | Server -> "the server has already stopped"
  | Owner -> "the server or the owner has already stopped"

(* The server says how many functions it has cancelled. *)
let is_counted place reason =
  match place, reason with
  | Server, _ | Owner, Calls.Let_go Caller_cancelled -> true
  | Owner, _ -> false

let logged place fn () =
  try fn ()
  with exn ->
    let backtrace = Printexc.get_raw_backtrace () in
    (match exn with
     | Eio.Cancel.Cancelled reason when Eio.Fiber.is_cancelled () ->
       if not (is_counted place reason) then
         Logger.error "Not finished in the background: %s" (have_stopped place)
     | _ -> Logger.error ~backtrace "Failed in the background: %s" (Printexc.to_string exn));
    (* When it was cancelled, that is what the switch has to see, whatever [fn] has made of
       it. *)
    Eio.Fiber.check ()

let run place ~hold fn =
  if not (hold (logged place fn)) then
    Logger.error "Not done in the background: %s" (have_stopped place)
