type t = {
  below : Network.flow;
  mutable written : int;
  mutable was_cut : bool;
}

let create below = { below; written = 0; was_cut = false }
let written t = t.written
let was_cut t = t.was_cut

module Flow = struct
  type nonrec t = t

  let read_methods = []

  let single_read t buffer =
    try Eio.Flow.single_read t.below buffer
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
