(* The number of bytes that the client lets this side send, and the time that it has to
   raise it. *)
module Window = struct
  type t = {
    timers : Timers.t;
    limit : float;
    mutable size : int;  (* can be negative *)
    mutable left : float;  (* seconds *)
    mutable used : int;  (* bytes since [left] was [limit] *)
    mutable wait : (Timers.limit * float) option;  (* that runs now, and its start *)
  }

  let create timers ~limit size = { timers; limit; size; left = limit; used = 0; wait = None }
  let is_open t = t.size > 0

  (* [false] when it would be larger than there can be. *)
  let widen t n =
    let fits = n <= Frame.max_number - t.size in
    if fits then t.size <- t.size + n;
    fits

  let use t n =
    t.size <- t.size - n;
    t.used <- t.used + n;
    if t.used >= Output.slice_size then begin
      t.used <- 0;
      t.left <- t.limit
    end

  (* The time runs while something waits for the window to open. *)
  let set_awaited t is_awaited ~on_end =
    match t.wait, is_awaited with
    | None, true ->
      t.wait <- Some (Timers.after ~shrinks:true t.timers t.left on_end, Timers.now t.timers)
    | Some (limit, start), false ->
      Timers.cancel limit;
      t.wait <- None;
      t.left <- t.left -. (Timers.now t.timers -. start)
    | None, false | Some _, true -> ()
end

type outcome = (unit, Output.failure) result

(* What a [send] waits for, or an [await_turn], which has no data yet. *)
type item = {
  asks : bool;  (* for a turn *)
  data : string;
  ends : bool;
  mutable from : int;  (* the bytes in front of it are with the operating system, or on the way *)
  set_outcome : outcome Eio.Promise.u;
}

let most_turns = 4

type t = {
  output : Output.t;
  timers : Timers.t;
  limit : float;
  encoder : Hpack.Encoder.t;
  (* Frames that need no window: the rest of [leaving], and then [added]. *)
  mutable leaving : string;
  mutable leaving_from : int;
  added : Buffer.t;
  (* The bytes of such frames since the beginning. *)
  mutable count_added : int;
  mutable count_left : int;
  flushes : (int * outcome Eio.Promise.u) Queue.t;  (* wait for that [count_left] *)
  streams : (int, stream) Hashtbl.t;
  (* Those that can send, and those that ask for a turn. The next one is the first. *)
  senders : (stream * item) Lwt_dllist.t;
  askers : (stream * item) Lwt_dllist.t;
  mutable turns : int;  (* how many streams have theirs now, at most [most_turns] *)
  window : Window.t;
  mutable first_size : int;  (* of the window of a new stream *)
  mutable on_work : unit Eio.Promise.u option;  (* wakes the fiber that writes *)
  failed : Output.failure Eio.Promise.t;
  set_failed : Output.failure Eio.Promise.u;
}

and stream = {
  owner : t;
  id : int;
  lock : Eio.Mutex.t;
  own_window : Window.t;
  mutable item : item option;  (* until its outcome is known *)
  mutable place : (stream * item) Lwt_dllist.node option;  (* in [senders] or [askers] *)
  mutable has_turn : bool;
  mutable ended : bool;
  mutable failure : Output.failure option;
  mutable sent : int;
}

let failed t = t.failed
let has_ended stream = stream.ended
let failure stream = stream.failure
let sent stream = stream.sent

let wake t =
  Option.iter (fun on_work -> Eio.Promise.resolve on_work ()) t.on_work;
  t.on_work <- None

let has_more item = item.from < String.length item.data

let end_turn stream =
  if stream.has_turn then begin
    stream.has_turn <- false;
    stream.owner.turns <- stream.owner.turns - 1
  end

let rec give_turns t =
  (* On a lost connection nobody has to get data any more. *)
  if t.turns < most_turns && not (Eio.Promise.is_resolved t.failed) then
    match Lwt_dllist.take_opt_l t.askers with
    | None -> ()
    | Some (stream, { set_outcome; _ }) ->
      stream.place <- None;
      stream.item <- None;
      stream.has_turn <- true;
      t.turns <- t.turns + 1;
      Eio.Promise.resolve set_outcome (Ok ());
      give_turns t

(* Who is in which line, who has a turn, and which windows are waited for, follows from the
   items and the sizes of the windows. These two bring it up to date after a change. *)
let rec update stream =
  let t = stream.owner in
  let is_open = Window.is_open stream.own_window in
  let line =
    match stream.item with
    | Some ({ asks = true; _ } as item) -> Some (t.askers, item)
    | Some item when has_more item -> Some (t.senders, item)
    | Some _ | None -> None
  in
  (match line with
   | Some (line, item) when is_open ->
     if Option.is_none stream.place then
       stream.place <- Some (Lwt_dllist.add_r (stream, item) line)
   | Some _ | None ->
     Option.iter Lwt_dllist.remove stream.place;
     stream.place <- None);
  Window.set_awaited stream.own_window
    (Option.is_some line && not is_open)
    ~on_end:(fun () -> close stream Output.Stalled);
  (* All of its data are on the way, or cannot leave now. *)
  if Option.is_some stream.item && Option.is_none stream.place then end_turn stream;
  give_turns t;
  update_connection t

and update_connection t =
  let is_awaited = not (Window.is_open t.window || Lwt_dllist.is_empty t.senders) in
  Window.set_awaited t.window is_awaited ~on_end:(fun () -> fail t Output.Stalled);
  wake t

and close stream failure =
  if Option.is_none stream.failure then stream.failure <- Some failure;
  Option.iter (fun item -> Eio.Promise.resolve item.set_outcome (Error failure)) stream.item;
  stream.item <- None;
  end_turn stream;
  update stream

and fail t failure =
  if not (Eio.Promise.is_resolved t.failed) then begin
    Eio.Promise.resolve t.set_failed failure;
    Hashtbl.iter (fun _ stream -> close stream failure) t.streams;
    Queue.iter (fun (_, set_outcome) -> Eio.Promise.resolve set_outcome (Error failure)) t.flushes;
    Queue.clear t.flushes
  end

let open_stream t id =
  let stream =
    {
      owner = t;
      id;
      lock = Eio.Mutex.create ();
      own_window = Window.create t.timers ~limit:t.limit t.first_size;
      item = None;
      place = None;
      has_turn = false;
      ended = false;
      failure = Eio.Promise.peek t.failed;
      sent = 0;
    }
  in
  Hashtbl.replace t.streams id stream;
  stream

let forget stream = Hashtbl.remove stream.owner.streams stream.id

(* Frames that need no window *)

let add t write =
  let before = Buffer.length t.added in
  write t.added;
  t.count_added <- t.count_added + Buffer.length t.added - before;
  wake t

let waiting t = t.count_added - t.count_left

let add_for stream write =
  let before = stream.owner.count_added in
  add stream.owner write;
  stream.sent <- stream.sent + stream.owner.count_added - before

let check failure = Option.iter (fun failure -> raise (Output.Failed failure)) failure

let await outcome =
  match Eio.Promise.await outcome with
  | Ok () -> ()
  | Error failure -> raise (Output.Failed failure)

let flush t =
  check (Eio.Promise.peek t.failed);
  if waiting t > 0 then begin
    let outcome, set_outcome = Eio.Promise.create () in
    Queue.add (t.count_added, set_outcome) t.flushes;
    await outcome
  end

let head stream ~ends fields =
  Timers.check_domain stream.owner.timers;
  check stream.failure;
  let block = Buffer.create 256 in
  Hpack.Encoder.encode stream.owner.encoder block fields;
  add_for stream (fun out ->
    Frame.fields out ~stream:stream.id ~ends_stream:ends (Buffer.contents block));
  stream.ended <- ends

let wait_for stream ~asks ~ends data =
  let outcome, set_outcome = Eio.Promise.create () in
  let item = { asks; data; ends; from = 0; set_outcome } in
  stream.item <- Some item;
  update stream;
  try await outcome
  with Eio.Cancel.Cancelled _ as exn ->
    (* What comes next would follow a part of these bytes. *)
    if item.from > 0 && Option.is_none stream.failure then stream.failure <- Some Interrupted;
    stream.item <- None;
    end_turn stream;
    update stream;
    raise exn

let send stream ~ends data =
  Timers.check_domain stream.owner.timers;
  Output.while_sent stream.owner.output [ data ] @@ fun () ->
  Eio.Mutex.use_ro stream.lock (fun () ->
    check stream.failure;
    if data <> "" then wait_for stream ~asks:false ~ends data
    else begin
      if ends then begin
        add_for stream (Frame.end_of_data ~stream:stream.id);
        stream.ended <- true
      end;
      flush stream.owner
    end)

let is_its_turn stream =
  stream.has_turn || (Window.is_open stream.own_window && stream.owner.turns < most_turns)

let await_turn stream =
  Timers.check_domain stream.owner.timers;
  Output.while_sent stream.owner.output [] @@ fun () ->
  Eio.Mutex.use_ro stream.lock (fun () ->
    check stream.failure;
    if not stream.has_turn then wait_for stream ~asks:true ~ends:false "")

(* Writing *)

(* Fills [slice] with frames that need no window, as far as there are any. *)
let take_added t slice =
  let rec take used =
    if t.leaving_from = String.length t.leaving then begin
      t.leaving <- Buffer.contents t.added;
      t.leaving_from <- 0;
      Buffer.reset t.added
    end;
    let n = min (Cstruct.length slice - used) (String.length t.leaving - t.leaving_from) in
    if n = 0 then used
    else begin
      Cstruct.blit_from_string t.leaving t.leaving_from slice used n;
      t.leaving_from <- t.leaving_from + n;
      take (used + n)
    end
  in
  take 0

(* Makes the next frame of [stream], with at most [room] bytes of data. The result is its
   size. *)
let take_data stream item frame ~room =
  let connection = stream.owner.window and own = stream.own_window in
  let left = String.length item.data - item.from in
  let most = min (min room Frame.max_size) (min connection.size own.size) in
  let n = min left most in
  let is_last = item.ends && n = left in
  let size = Frame.header_size + n in
  Frame.set_data_header frame ~stream:stream.id ~ends_stream:is_last n;
  Cstruct.blit_from_string item.data item.from frame Frame.header_size n;
  item.from <- item.from + n;
  Window.use connection n;
  Window.use own n;
  stream.sent <- stream.sent + size;
  if is_last then stream.ended <- true;
  size

(* A frame is not cut to less than this only because a slice is nearly full. *)
let least_room = 1024

(* Adds data to [slice] behind the first [used] bytes. The result is the number of bytes
   that are used then, and the streams whose item ends in this slice. *)
let rec take_turns t slice used finished =
  let room = Cstruct.length slice - used - Frame.header_size in
  if room < least_room || not (Window.is_open t.window) then used, finished
  else
    match Lwt_dllist.take_opt_l t.senders with
    | None -> used, finished
    | Some (stream, item) ->
      stream.place <- None;
      let size = take_data stream item (Cstruct.shift slice used) ~room in
      update stream;
      take_turns t slice (used + size)
        (if has_more item then finished else stream :: finished)

let rec answer_flushes t =
  match Queue.peek_opt t.flushes with
  | Some (count, set_outcome) when count <= t.count_left ->
    ignore (Queue.take t.flushes);
    Eio.Promise.resolve set_outcome (Ok ());
    answer_flushes t
  | Some _ | None -> ()

(* For all that could leave now. [take_turns] stops when there is less room left than it
   wants for one frame more. *)
let room_for_all t =
  let add (_, item) sum = sum + Frame.header_size + String.length item.data - item.from in
  Lwt_dllist.fold_l add t.senders (waiting t) + Frame.header_size + least_room

let write_slice t =
  let without_window = ref 0 and finished = ref [] in
  Output.send_slice t.output ~room:(room_for_all t) (fun slice ->
    without_window := take_added t slice;
    (* The data of a stream cannot overtake its head: when that is not in the slice, the
       slice is full. *)
    let used, streams = take_turns t slice !without_window [] in
    finished := streams;
    used);
  t.count_left <- t.count_left + !without_window;
  answer_flushes t;
  List.iter
    (fun stream ->
      (* It is gone when the stream was closed meanwhile. *)
      Option.iter (fun item -> Eio.Promise.resolve item.set_outcome (Ok ())) stream.item;
      stream.item <- None)
    !finished

let rec write t =
  if not (Eio.Promise.is_resolved t.failed) then begin
    if waiting t > 0 || (Window.is_open t.window && not (Lwt_dllist.is_empty t.senders)) then
      write_slice t
    else begin
      let work, on_work = Eio.Promise.create () in
      t.on_work <- Some on_work;
      Eio.Promise.await work
    end;
    write t
  end

let create ~sw ~timers ~limit output =
  let failed, set_failed = Eio.Promise.create () in
  let t =
    {
      output;
      timers;
      limit;
      encoder = Hpack.Encoder.create ();
      leaving = "";
      leaving_from = 0;
      added = Buffer.create 256;
      count_added = 0;
      count_left = 0;
      flushes = Queue.create ();
      streams = Hashtbl.create 16;
      senders = Lwt_dllist.create ();
      askers = Lwt_dllist.create ();
      turns = 0;
      window = Window.create timers ~limit Frame.default_window;
      first_size = Frame.default_window;
      on_work = None;
      failed;
      set_failed;
    }
  in
  Eio.Fiber.fork_daemon ~sw (fun () ->
    (try write t with Output.Failed failure -> fail t failure);
    `Stop_daemon);
  t

(* What the client allows *)

let too_large ~whole_connection =
  Error
    {
      Frame.whole_connection;
      code = Flow_control_error;
      why = "a window that is larger than there can be";
    }

let allow t n =
  if Window.widen t.window n then Ok (update_connection t) else too_large ~whole_connection:true

let allow_stream stream n =
  if Window.widen stream.own_window n then Ok (update stream)
  else too_large ~whole_connection:false

(* The windows of all streams change by the difference (RFC 9113 §6.9.2). *)
let set_first_size t size =
  let more = size - t.first_size in
  t.first_size <- size;
  let all_fit = ref true in
  if more <> 0 then
    Hashtbl.iter
      (fun _ stream ->
        if Window.widen stream.own_window more then update stream else all_fit := false)
      t.streams;
  if !all_fit then Ok () else too_large ~whole_connection:true

let apply t settings =
  let first_size =
    List.fold_left
      (fun first_size (setting : Frame.setting) ->
        match setting with
        | Initial_window_size size -> size
        | Header_table_size size ->
          Hpack.Encoder.set_table_size t.encoder size;
          first_size
        (* No frame is longer than every client has to take, nothing is pushed, and what
           a client says about the size of a head is advice (§6.5.2). *)
        | Enable_push _ | Max_concurrent_streams _ | Max_frame_size _ | Max_header_list_size _
          -> first_size)
      t.first_size settings
  in
  (* To go through all streams for each value would be much work for a small frame. *)
  set_first_size t first_size
