let has_stopped = "the server has already stopped"

let logged fn () =
  try fn ()
  with exn ->
    let backtrace = Printexc.get_raw_backtrace () in
    (match exn with
     | Eio.Cancel.Cancelled (Calls.Let_go Not_held) when Eio.Fiber.is_cancelled () ->
       Logger.error "Not finished in the background: %s" has_stopped
     (* The server says how many it has cancelled. *)
     | Eio.Cancel.Cancelled _ when Eio.Fiber.is_cancelled () -> ()
     | _ -> Logger.error ~backtrace "Failed in the background: %s" (Printexc.to_string exn));
    (* When it was cancelled, that is what the switch has to see, whatever [fn] has made of
       it. *)
    Eio.Fiber.check ()

let run ~hold fn =
  if not (hold (logged fn)) then Logger.error "Not done in the background: %s" has_stopped
