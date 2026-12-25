exception Full

type t = {
  source : Eio.Flow.source_ty Eio.Resource.t;
  reads_in : Eio.Switch.t option;
  max_size : int;
  mutable buffer : Cstruct.t;
  (* What has arrived is [length] bytes of [buffer] from [start]. *)
  mutable start : int;
  mutable length : int;
  (* The last read filled the buffer: there is probably more to come. *)
  mutable crowded : bool;
  mutable ended : bool;
  (* The read that runs in a fiber of its own. It writes behind the bytes that
     have arrived, and that place stays where it is: [consume] moves [start]
     and [length] together, and [make_room] only runs before a read. *)
  mutable reading : unit Eio.Promise.t option;
}

let default_initial_size = 4096

let create ?(initial_size = default_initial_size) ?reads_in ~max_size source =
  if max_size <= 0 then invalid_arg "Input.create: max_size must be positive";
  {
    source = (source :> Eio.Flow.source_ty Eio.Resource.t);
    reads_in;
    max_size;
    buffer = Cstruct.create (min initial_size max_size);
    start = 0;
    length = 0;
    crowded = false;
    ended = false;
    reading = None;
  }

let peek t = Cstruct.sub t.buffer t.start t.length
let length t = t.length
let max_size t = t.max_size

let consume t n =
  if n < 0 || n > t.length then
    invalid_arg (Printf.sprintf "Input.consume: %d of %d bytes" n t.length);
  t.start <- t.start + n;
  t.length <- t.length - n

let move_to t buffer =
  Cstruct.blit t.buffer t.start buffer 0 t.length;
  t.buffer <- buffer;
  t.start <- 0

(* Leaves at least one free byte behind the bytes that have arrived, if there
   are fewer than [max_size]. *)
let make_room t =
  if t.length = 0 then t.start <- 0;
  let capacity = Cstruct.length t.buffer in
  if capacity < t.max_size && (t.crowded || t.length = capacity) then
    move_to t (Cstruct.create (min t.max_size (2 * capacity)))
  else if t.start + t.length = capacity then move_to t t.buffer

(* Only one read runs at a time: the caller has seen that [t.reading] is
   [None], or runs as [t.reading]. *)
let read_once t =
  make_room t;
  let room = Cstruct.shift t.buffer (t.start + t.length) in
  match Eio.Flow.single_read t.source room with
  | got ->
    t.length <- t.length + got;
    t.crowded <- got = Cstruct.length room
  | exception (End_of_file | Eio.Io _) -> t.ended <- true

let start_reading ~sw t =
  let finished, finish = Eio.Promise.create () in
  t.reading <- Some finished;
  Eio.Fiber.fork_daemon ~sw (fun () ->
    read_once t;
    t.reading <- None;
    Eio.Promise.resolve finish ();
    `Stop_daemon);
  finished

(* Waits until one read has ended: the one that runs, or a new one. *)
let await_read t ~reads_in =
  match t.reading, reads_in with
  | Some finished, _ -> Eio.Promise.await finished
  | None, Some sw -> Eio.Promise.await (start_reading ~sw t)
  | None, None -> read_once t

let rec ensure t n =
  if t.length < n then begin
    if n > t.max_size then raise Full;
    if t.ended then raise End_of_file;
    await_read t ~reads_in:t.reads_in;
    ensure t n
  end

let read_ahead ~sw t =
  if t.ended then `End
  else if t.length = t.max_size then `Full
  else begin
    await_read t ~reads_in:(Some sw);
    if t.ended then `End else `More
  end
