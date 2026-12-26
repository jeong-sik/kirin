exception Full

(* What the last read says about the size that the buffer should have. *)
type last_read =
  | Filled_it  (* there is probably more to come *)
  | Small  (* it would not have filled the first buffer *)
  | Neither

type t = {
  source : Eio.Flow.source_ty Eio.Resource.t;
  reads_in : Eio.Switch.t option;
  initial_size : int;
  mutable max_size : int;
  mutable buffer : Cstruct.t;
  (* What has arrived is [length] bytes of [buffer] from [start]. *)
  mutable start : int;
  mutable length : int;
  mutable last_read : last_read;
  mutable ended : bool;
  mutable received : int;  (* bytes that have arrived since the beginning *)
  (* Resolved when the running read is over. Everybody who needs more waits
     for that one: two reads at a time would write to the same place. A read
     writes behind the bytes that have arrived, and that place stays where it
     is: [consume] moves [start] and [length] together, and [make_room] only
     runs before a read. *)
  mutable reading : unit Eio.Promise.t option;
}

let default_initial_size = 4096

let create ?(initial_size = default_initial_size) ?reads_in ~max_size source =
  if max_size <= 0 then invalid_arg "Input.create: max_size must be positive";
  let initial_size = min initial_size max_size in
  {
    source = (source :> Eio.Flow.source_ty Eio.Resource.t);
    reads_in;
    initial_size;
    max_size;
    buffer = Cstruct.create initial_size;
    start = 0;
    length = 0;
    last_read = Neither;
    ended = false;
    received = 0;
    reading = None;
  }

let peek t = Cstruct.sub t.buffer t.start t.length
let length t = t.length
let max_size t = t.max_size
let allow t size = t.max_size <- max t.max_size size
let received t = t.received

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
  if capacity < t.max_size && (t.last_read = Filled_it || t.length = capacity) then
    move_to t (Cstruct.create (min t.max_size (2 * capacity)))
  else if t.length = 0 && t.last_read = Small && capacity > t.initial_size then
    t.buffer <- Cstruct.create t.initial_size
  else if t.start + t.length = capacity then move_to t t.buffer

(* Announces a read. The caller has seen that none is running, and calls the
   function in the result when its read is over. *)
let begin_read t =
  let over, set_over = Eio.Promise.create () in
  t.reading <- Some over;
  let finish () =
    t.reading <- None;
    Eio.Promise.resolve set_over ()
  in
  over, finish

let read_once t ~finish =
  make_room t;
  let room = Cstruct.shift t.buffer (t.start + t.length) in
  match Eio.Flow.single_read t.source room with
  | got ->
    t.length <- t.length + got;
    t.received <- t.received + got;
    t.last_read <-
      (if got = Cstruct.length room then Filled_it
       else if got < t.initial_size then Small
       else Neither);
    finish ()
  | exception (End_of_file | Eio.Io _) ->
    t.ended <- true;
    finish ()
  | exception exn ->
    let backtrace = Printexc.get_raw_backtrace () in
    finish ();
    Printexc.raise_with_backtrace exn backtrace

(* Waits until one read is over: the one that runs, or a new one. Nothing may
   have arrived then, when the fiber that read was cancelled. *)
let await_read t ~reads_in =
  match t.reading, reads_in with
  | Some over, _ -> Eio.Promise.await over
  | None, None ->
    let _, finish = begin_read t in
    read_once t ~finish
  | None, Some sw ->
    let over, finish = begin_read t in
    Eio.Fiber.fork_daemon ~sw (fun () -> read_once t ~finish; `Stop_daemon);
    Eio.Promise.await over

let rec ensure t n =
  if t.length < n then begin
    if n > t.max_size then raise Full;
    if t.ended then raise End_of_file;
    await_read t ~reads_in:t.reads_in;
    ensure t n
  end

let read_ahead ~sw t =
  let before = t.received in
  let rec wait () =
    if t.received > before then `More
    else if t.ended then `End
    else if t.length = t.max_size then `Full
    else begin
      await_read t ~reads_in:(Some sw);
      wait ()
    end
  in
  wait ()
