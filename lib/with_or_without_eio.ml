let yield () = try Eio.Fiber.yield () with Effect.Unhandled _ -> ()
let is_cancelled () = try Eio.Fiber.is_cancelled () with Effect.Unhandled _ -> false

let in_thread f =
  match Eio_unix.run_in_systhread ~label:"kirin file" f with
  | result -> result
  | exception Effect.Unhandled _ -> f ()
