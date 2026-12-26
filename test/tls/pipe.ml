(* A connection in memory. What one end has written waits there until the other
   one reads it. A test says how much may wait, so a write can be like one to a
   client that does not read. *)

type direction = {
  mutable waiting : string;  (* written and not read yet *)
  mutable capacity : int;  (* of [waiting]; what is more has to wait outside *)
  mutable passed : int;  (* bytes read so far *)
  mutable ended : bool;
  changed : Eio.Condition.t;
}

type t = {
  incoming : direction;
  outgoing : direction;
}

let direction () =
  {
    waiting = "";
    capacity = max_int;
    passed = 0;
    ended = false;
    changed = Eio.Condition.create ();
  }

(* Both ends. *)
let create () =
  let one = direction () and other = direction () in
  { incoming = one; outgoing = other }, { incoming = other; outgoing = one }

let other_end t = { incoming = t.outgoing; outgoing = t.incoming }

let rec until direction condition =
  if not (condition ()) then begin
    Eio.Condition.await_no_mutex direction.changed;
    until direction condition
  end

let change direction fn =
  fn ();
  Eio.Condition.broadcast direction.changed

(* From now on, so much of what [t] writes may wait. *)
let allow t capacity = change t.outgoing (fun () -> t.outgoing.capacity <- capacity)

(* The connection breaks off, without a goodbye of TLS. *)
let cut t = change t.outgoing (fun () -> t.outgoing.ended <- true)

module Flow = struct
  type nonrec t = t

  let read_methods = []

  let single_read t buffer =
    let d = t.incoming in
    until d (fun () -> d.waiting <> "" || d.ended);
    if d.waiting = "" then raise End_of_file;
    let n = min (Cstruct.length buffer) (String.length d.waiting) in
    change d (fun () ->
      Cstruct.blit_from_string d.waiting 0 buffer 0 n;
      d.waiting <- String.sub d.waiting n (String.length d.waiting - n);
      d.passed <- d.passed + n);
    n

  let single_write t buffers =
    let d = t.outgoing in
    let room () = d.capacity - String.length d.waiting in
    until d (fun () -> room () > 0 || d.ended);
    if d.ended then raise (Eio.Net.err (Connection_reset Eio_mock.Simulated_failure));
    let text = Cstruct.copyv buffers in
    let n = min (room ()) (String.length text) in
    change d (fun () -> d.waiting <- d.waiting ^ String.sub text 0 n);
    n

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src

  let shutdown t = function
    | `Receive -> ()
    | `Send | `All -> cut t
end

let flow =
  let ops = Eio.Flow.Pi.two_way (module Flow) in
  fun t -> Eio.Resource.T (t, ops)
