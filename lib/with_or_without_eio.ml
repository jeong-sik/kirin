let yield () = Eio.Fiber.yield ()
let is_cancelled () = Eio.Fiber.is_cancelled ()

let in_thread f =
  match Eio_unix.run_in_systhread ~label:"kirin file" f with
  | result -> result
  | exception Effect.Unhandled _ -> f ()
