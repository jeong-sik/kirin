(* A connection in memory: two directions, and a flow for each end.

   It is no kinder than a socket is with Eio. A read or a write waits for its turn before it
   does anything, so one that is cancelled at once does nothing. And whoever waits for the
   other side learns a turn later that something has changed. *)

(* What one side has sent waits here until the other one reads it. *)
type direction = {
  mutable waiting : string;
  mutable capacity : int;  (* how many bytes may wait *)
  mutable state : [ `Open | `Ended | `Reset | `Reset_by_next_write | `Nobody_reads ];
  changed : Eio.Condition.t;
}

let direction () =
  { waiting = ""; capacity = max_int; state = `Open; changed = Eio.Condition.create () }

let change direction fn =
  fn ();
  Eio.Condition.broadcast direction.changed

let set_state direction state = change direction (fun () -> direction.state <- state)
let connection_reset () = Eio.Net.err (Connection_reset Eio_mock.Simulated_failure)

let rec read direction buffer =
  Eio.Fiber.yield ();
  match direction.waiting, direction.state with
  | "", `Ended -> raise End_of_file
  | "", `Reset -> raise (connection_reset ())
  (* Whoever closes a connection does not end a read of its own that still runs. *)
  | "", (`Open | `Reset_by_next_write | `Nobody_reads) ->
    Eio.Condition.await_no_mutex direction.changed;
    read direction buffer
  | waiting, _ ->
    let n = min (Cstruct.length buffer) (String.length waiting) in
    Cstruct.blit_from_string waiting 0 buffer 0 n;
    change direction (fun () ->
      direction.waiting <- String.sub waiting n (String.length waiting - n));
    n

(* Some of the bytes, as many as there is room for. *)
let rec write direction data =
  Eio.Fiber.yield ();
  match direction.state with
  | `Ended | `Reset | `Reset_by_next_write | `Nobody_reads -> raise (connection_reset ())
  | `Open ->
    let room = direction.capacity - String.length direction.waiting in
    if room <= 0 then begin
      Eio.Condition.await_no_mutex direction.changed;
      write direction data
    end
    else begin
      let taken = String.sub data 0 (min room (String.length data)) in
      change direction (fun () -> direction.waiting <- direction.waiting ^ taken);
      taken
    end

(* One end of a connection. *)
type side = {
  incoming : direction;
  outgoing : direction;
  on_write : string -> unit;
  on_goodbye : unit -> unit;
}

module Flow = struct
  type t = side

  let read_methods = []
  let single_read t buffer = read t.incoming buffer

  let single_write t buffers =
    if t.outgoing.state = `Reset_by_next_write then begin
      set_state t.outgoing `Reset;
      set_state t.incoming `Reset
    end;
    let taken = write t.outgoing (Cstruct.copyv buffers) in
    t.on_write taken;
    String.length taken

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src

  let shutdown t = function
    | `Receive -> ()
    | `Send | `All ->
      t.on_goodbye ();
      if t.outgoing.state = `Open then set_state t.outgoing `Ended
end

let flow =
  let ops = Eio.Flow.Pi.two_way (module Flow) in
  fun side -> Eio.Resource.T (side, ops)
