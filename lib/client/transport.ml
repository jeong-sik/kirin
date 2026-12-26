type t = {
  below : Network.flow;
  mutable written : int;
  mutable was_cut : bool;
  mutable waits : bool;  (* whether a read waits for the server *)
}

let create below = { below; written = 0; was_cut = false; waits = true }
let written t = t.written
let was_cut t = t.was_cut

exception Nothing_there

(* The read gets one turn, and needs it: with the [posix] backend of Eio it begins only
   then, and not at all in a fiber that was cancelled before. What it has got counts also
   when the cancellation was faster: with [io_uring] the result comes later. *)
let read_what_is_there below buffer =
  let first_result a b = if Option.is_some a then a else b in
  match
    Eio.Fiber.first ~combine:first_result
      (fun () -> Some (Eio.Flow.single_read below buffer))
      (fun () ->
        Eio.Fiber.yield ();
        None)
  with
  | Some n -> n
  | None -> raise Nothing_there

let without_waiting t fn =
  t.waits <- false;
  Fun.protect ~finally:(fun () -> t.waits <- true) @@ fun () ->
  match fn () with
  | result -> Some result
  | exception Nothing_there -> None

module Flow = struct
  type nonrec t = t

  let read_methods = []

  let single_read t buffer =
    try
      if t.waits then Eio.Flow.single_read t.below buffer
      else read_what_is_there t.below buffer
    with Eio.Io _ as exn ->
      let backtrace = Printexc.get_raw_backtrace () in
      t.was_cut <- true;
      Printexc.raise_with_backtrace exn backtrace

  let single_write t buffers =
    let taken = Eio.Flow.single_write t.below buffers in
    t.written <- t.written + taken;
    taken

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src
  let shutdown t how = Eio.Flow.shutdown t.below how
end

let flow =
  let ops = Eio.Flow.Pi.two_way (module Flow) in
  fun t -> Eio.Resource.T (t, ops)
