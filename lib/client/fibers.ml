type t = {
  to_start : (unit -> unit) Eio.Stream.t;
  closing : unit Eio.Promise.t;
}

let start t fn = Eio.Stream.add t.to_start fn
let closing t = t.closing

let create ~sw =
  Eio.Switch.check sw;
  let closing, set_closing = Eio.Promise.create () in
  let t = { to_start = Eio.Stream.create max_int; closing } in
  let rec start_each () =
    let fn = Eio.Stream.take t.to_start in
    Eio.Fiber.fork_daemon ~sw (fun () ->
      fn ();
      `Stop_daemon);
    start_each ()
  in
  Eio.Fiber.fork_daemon ~sw start_each;
  Eio.Fiber.fork_daemon ~sw (fun () ->
    Fun.protect Eio.Fiber.await_cancel ~finally:(Eio.Promise.resolve set_closing));
  t
