type t = {
  there : Wire.way;  (* what the test sends *)
  back : Wire.way;
  received : Buffer.t;
  mutable writes : (float * string) list;  (* the last one first *)
  mutable ended_at : float option;
  closed : float Eio.Promise.t;
}

let pair hosts =
  let { Event_loop.clock; _ } = Hosts.time hosts and portion = Hosts.portion hosts in
  let now () = Eio.Time.now clock in
  let closed, set_closed = Eio.Promise.create () in
  let t =
    {
      there = Wire.way ~portion ~room:max_int;
      back = Wire.way ~portion ~room:max_int;
      received = Buffer.create 1000;
      writes = [];
      ended_at = None;
      closed;
    }
  in
  let on_write bytes =
    Buffer.add_string t.received bytes;
    t.writes <- (now (), bytes) :: t.writes
  in
  ( t,
    Wire.socket ~reads:t.there ~writes:t.back ~on_write
      ~on_end:(fun () -> t.ended_at <- Some (now ()))
      ~on_close:(fun () -> Eio.Promise.resolve set_closed (now ()))
      () )

let connect hosts text =
  let t, socket = pair hosts in
  if not (Hosts.arrive hosts (Origin.of_string text) socket) then
    failwith (Printf.sprintf "Kirin_testing.Connection.connect: nobody is at %S" text);
  t

let flow t = Wire.socket ~reads:t.back ~writes:t.there ()
let send t bytes = Wire.put t.there bytes
let leave t = Wire.finish t.there

let reset t =
  Wire.break t.there;
  Wire.break t.back

let take_only t n = Wire.set_room t.back n
let received t = Buffer.contents t.received
let writes t = List.rev t.writes
let bytes_read t = Wire.bytes_read t.there
let ended_at t = t.ended_at
let await_closed t = Eio.Promise.await t.closed
let is_closed t = Eio.Promise.is_resolved t.closed
