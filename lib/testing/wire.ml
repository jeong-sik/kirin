type socket = [ `Generic ] Eio.Net.stream_socket_ty Eio.Resource.t

type way = {
  pieces : string Queue.t;  (* a read gets no more than one of them, and none is empty *)
  mutable used : int;  (* how much of the first one was read *)
  mutable room : int;
  mutable state : [ `Open | `Ended | `Broken ];
  mutable bytes_read : int;
  changed : Eio.Condition.t;
}

let way ~room =
  {
    pieces = Queue.create ();
    used = 0;
    room;
    state = `Open;
    bytes_read = 0;
    changed = Eio.Condition.create ();
  }

let change way fn =
  fn ();
  Eio.Condition.broadcast way.changed

(* All fibers of a connection are in one domain, so nothing happens between the look at a
   way and the wait. *)
let await_change way = Eio.Condition.await_no_mutex way.changed

let set_room way room = change way (fun () -> way.room <- room)
let add way bytes = change way (fun () -> Queue.add bytes way.pieces)

let put way bytes =
  if bytes <> "" then begin
    way.room <- way.room - String.length bytes;
    add way bytes
  end

let finish way = if way.state = `Open then change way (fun () -> way.state <- `Ended)
let break way = change way (fun () -> way.state <- `Broken)
let bytes_read way = way.bytes_read
let is_broken () = Eio.Net.err (Connection_reset Eio_mock.Simulated_failure)

let rec read way buffer =
  match Queue.peek_opt way.pieces, way.state with
  | Some piece, _ ->
    let n = Int.min (Cstruct.length buffer) (String.length piece - way.used) in
    Cstruct.blit_from_string piece way.used buffer 0 n;
    change way (fun () ->
      way.used <- way.used + n;
      way.room <- way.room + n;
      way.bytes_read <- way.bytes_read + n;
      if way.used = String.length piece then begin
        ignore (Queue.pop way.pieces : string);
        way.used <- 0
      end);
    n
  | None, `Ended -> raise End_of_file
  | None, `Broken -> raise (is_broken ())
  | None, `Open ->
    await_change way;
    read way buffer

type side = {
  reads : way;
  writes : way;
  deliver : string -> unit;
  on_end : unit -> unit;
  on_close : unit -> unit;
  mutable is_closed : bool;
}

module Flow = struct
  type t = side

  let read_methods = []
  let single_read side buffer = read side.reads buffer

  let rec single_write side buffers =
    (* As on a real connection, the others get their turn first. *)
    Eio.Fiber.yield ();
    let way = side.writes in
    match way.state with
    | `Broken -> raise (is_broken ())
    | `Ended -> failwith "Something was written after the end of its side of the connection"
    | `Open when way.room = 0 ->
      await_change way;
      single_write side buffers
    | `Open ->
      let taken = Cstruct.create (Int.min way.room (Cstruct.lenv buffers)) in
      let n, _rest = Cstruct.fillv ~src:buffers ~dst:taken in
      way.room <- way.room - n;
      if n > 0 then side.deliver (Cstruct.to_string taken);
      n

  let copy side ~src = Eio.Flow.Pi.simple_copy ~single_write side ~src

  let shutdown side = function
    | `Receive -> ()
    | `Send | `All ->
      if side.writes.state = `Open then begin
        finish side.writes;
        side.on_end ()
      end
end

let close side =
  if not side.is_closed then begin
    side.is_closed <- true;
    Flow.shutdown side `Send;
    break side.reads;
    side.on_close ()
  end

let socket ~reads ~writes ?(deliver = add writes) ?(on_end = ignore) ?(on_close = ignore) () :
    socket =
  let side = { reads; writes; deliver; on_end; on_close; is_closed = false } in
  let bindings =
    Eio.Resource.H (Eio.Resource.Close, close)
    :: Eio.Resource.bindings (Eio.Flow.Pi.two_way (module Flow))
  in
  Eio.Resource.T (side, Eio.Resource.handler bindings)

(* About what the operating systems of both sides hold for a program that does not read. *)
let window = 65_536

let pair () =
  let there = way ~room:window and back = way ~room:window in
  socket ~reads:back ~writes:there (), socket ~reads:there ~writes:back ()
