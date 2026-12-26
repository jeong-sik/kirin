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
let after_the_end () = failwith "Something was sent after the end of this side of the connection"

let put way bytes =
  match way.state with
  | `Ended -> after_the_end ()
  | `Broken -> ()
  | `Open ->
    if bytes <> "" then
      change way (fun () ->
        way.room <- way.room - String.length bytes;
        Queue.add bytes way.pieces)

let finish way = if way.state = `Open then change way (fun () -> way.state <- `Ended)
let break way = change way (fun () -> way.state <- `Broken)
let bytes_read way = way.bytes_read
let is_broken () = Eio.Net.err (Connection_reset Eio_mock.Simulated_failure)

type side = {
  reads : way;
  writes : way;
  on_write : string -> unit;
  on_end : unit -> unit;
  on_close : unit -> unit;
  mutable listens : bool;
  mutable running : int;  (* reads and writes *)
  mutable is_closed : bool;  (* none can begin any more *)
}

let hang_up side =
  finish side.writes;
  break side.reads;
  side.on_close ()

(* As with a file descriptor of Eio, what still runs on this end goes on, and until that is
   over the other end notices nothing. *)
let close side =
  if not side.is_closed then begin
    side.is_closed <- true;
    if side.running = 0 then hang_up side
  end

let using side fn =
  if side.is_closed then invalid_arg "Kirin_testing: this end of the connection is closed";
  side.running <- side.running + 1;
  Fun.protect fn ~finally:(fun () ->
    side.running <- side.running - 1;
    if side.is_closed && side.running = 0 then hang_up side)

let rec read side buffer =
  let way = side.reads in
  match Queue.peek_opt way.pieces, way.state with
  | _ when not side.listens -> raise End_of_file
  | Some piece, _ ->
    let n = Int.min (Cstruct.length buffer) (String.length piece - way.used) in
    Cstruct.blit_from_string piece way.used buffer 0 n;
    change way (fun () ->
      way.used <- way.used + n;
      way.room <- (if way.room > max_int - n then max_int else way.room + n);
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
    read side buffer

let rec write side buffers =
  let way = side.writes in
  match way.state with
  | `Broken -> raise (is_broken ())
  | `Ended -> after_the_end ()
  | `Open when way.room = 0 ->
    await_change way;
    write side buffers
  | `Open ->
    let taken = Cstruct.create (Int.min way.room (Cstruct.lenv buffers)) in
    let n, _rest = Cstruct.fillv ~src:buffers ~dst:taken in
    let bytes = Cstruct.to_string taken in
    put way bytes;
    if n > 0 then side.on_write bytes;
    n

let end_reading side = change side.reads (fun () -> side.listens <- false)

let end_writing side =
  if side.writes.state = `Open then begin
    finish side.writes;
    side.on_end ()
  end

module Flow = struct
  type t = side

  let read_methods = []

  (* As with the sockets of Eio on macOS, the others get their turn once, before anything
     is done. So what is cancelled at once does nothing, and what was woken up is done, or
     fails, although its fiber was cancelled meanwhile. *)
  let in_turn side fn =
    using side (fun () ->
      Eio.Fiber.yield ();
      fn side)

  let single_read side buffer = in_turn side (fun side -> read side buffer)
  let single_write side buffers = in_turn side (fun side -> write side buffers)
  let copy side ~src = Eio.Flow.Pi.simple_copy ~single_write side ~src

  let shutdown side command =
    using side (fun () ->
      match command with
      | `Receive -> end_reading side
      | `Send -> end_writing side
      | `All ->
        end_reading side;
        end_writing side)
end

let socket ~reads ~writes ?(on_write = ignore) ?(on_end = ignore) ?(on_close = ignore) () :
    socket =
  let side =
    {
      reads;
      writes;
      on_write;
      on_end;
      on_close;
      listens = true;
      running = 0;
      is_closed = false;
    }
  in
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
