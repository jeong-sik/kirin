type t = {
  transport : Transport.t;
  outbox : Outbox.t;
  decoder : Hpack.Decoder.t;
  streams : Streams.t;
  mutable used : int;  (* of the window of the connection *)
}

let limits t = t.transport.shared.limits

let ( let* ) = Result.bind
let connection_error code why = Error { Frame.whole_connection = true; code; why }
let stream_error code why = Error { Frame.whole_connection = false; code; why }

(* One whole frame, and when its first byte was there. The payload stays where it is until
   the next frame is read. *)
let next_frame t =
  let { Transport.input; shared = { timers; _ }; _ } = t.transport in
  Input.ensure input Frame.header_size;
  let start = Timers.now timers in
  let header = Frame.header (Input.peek input) in
  if header.length > Frame.max_size then
    connection_error Frame_size_error "a frame that is longer than this side allows"
  else begin
    let size = Frame.header_size + header.length in
    Input.ensure input size;
    let payload = Cstruct.sub (Input.peek input) Frame.header_size header.length in
    Input.consume input size;
    Ok (start, header, payload)
  end

(* Fields *)

(* A block of fields can be longer than a frame. Then the frames of all others have to wait
   (§6.10). *)
let rest_of_block t id first =
  let { Limits.head_size; _ } = limits t in
  let block = Buffer.create (2 * Frame.max_size) in
  let add bytes = Buffer.add_string block (Cstruct.to_string bytes) in
  let rec read () =
    let* _, header, payload = next_frame t in
    match Frame.parse header payload with
    | Ok (More_fields { block = more; ends_block }) when header.stream = id ->
      add more;
      if Buffer.length block > head_size then
        connection_error Enhance_your_calm "the header fields are too long"
      else if ends_block then Ok (Buffer.contents block)
      else
        let* () = if Cstruct.length more = 0 then Streams.charge t.streams else Ok () in
        read ()
    | Ok _ | Error _ ->
      connection_error Protocol_error "another frame in the middle of a block of fields"
  in
  add first;
  read ()

(* [fields] is [None] when there were too many. Nobody reads them. *)
let on_trailers stream fields ~ends_stream =
  let inbox = Streams.inbox stream in
  if Inbox.is_finished inbox then
    stream_error Stream_closed "HEADERS after the end of the request"
  else if not ends_stream then
    stream_error Protocol_error "HEADERS in the middle of the request"
  else
    match Option.map Field_section.trailers fields with
    | Some (Error why) -> stream_error Protocol_error why
    | Some (Ok ()) | None -> Inbox.finish inbox

let on_fields t id block ~ends_stream ~ends_block ~start =
  let* block = if ends_block then Ok (Cstruct.to_string block) else rest_of_block t id block in
  (* Whatever becomes of them: the next block counts on this one. *)
  let* fields =
    match Hpack.Decoder.decode t.decoder ~limit:(limits t).head_size block with
    | Ok fields -> Ok (Some fields)
    | Error Too_large -> Ok None
    | Error (Malformed why) -> connection_error Compression_error why
  in
  match Streams.state t.streams id with
  | Idle when Streams.is_from_client id -> Streams.serve t.streams id fields ~ends_stream ~start
  | Idle -> connection_error Protocol_error "a client opens streams with odd numbers"
  | Open stream -> on_trailers stream fields ~ends_stream
  | Ended_here -> Ok ()
  | Closed -> connection_error Stream_closed "HEADERS for a stream that is closed"

(* The other frames *)

let not_open = "a frame for a stream that was not opened"

(* What the client has used of the window of the connection, it gets back at once: that window
   is as large as can be. How much waits here is what the windows of the streams say, so one
   that nobody reads does not stop the others. *)
let give_back t size =
  t.used <- t.used + size;
  if t.used > Frame.max_number / 2 then begin
    Outbox.add t.outbox (fun out -> Frame.window out ~stream:0 t.used);
    t.used <- 0
  end

let on_data t (header : Frame.header) data ~ends_stream =
  give_back t header.length;
  let is_empty = Cstruct.length data = 0 && not ends_stream in
  let* () = if is_empty then Streams.charge t.streams else Ok () in
  match Streams.state t.streams header.stream with
  | Idle -> connection_error Protocol_error not_open
  | Open stream when not (Inbox.is_finished (Streams.inbox stream)) ->
    let inbox = Streams.inbox stream in
    let* () = Inbox.add inbox ~size:header.length data in
    if ends_stream then Inbox.finish inbox else Ok ()
  | Open _ | Closed -> stream_error Stream_closed "DATA after the end of the request"
  | Ended_here -> Ok ()

let on_reset t id code =
  match Streams.state t.streams id with
  | Idle -> connection_error Protocol_error not_open
  | Open stream -> Streams.given_up t.streams stream code
  | Ended_here | Closed -> Ok ()

let on_window t id n =
  if id = 0 then Outbox.allow t.outbox n
  else
    match Streams.state t.streams id with
    | Idle -> connection_error Protocol_error not_open
    | Open stream -> Outbox.allow_stream (Streams.out stream) n
    | Ended_here | Closed -> Ok ()

let on_settings t settings =
  let* () = Outbox.apply t.outbox settings in
  Outbox.add t.outbox Frame.settings_acknowledged;
  Streams.charge t.streams

let on_frame t (header : Frame.header) ~start : Frame.t -> (unit, Frame.error) result = function
  | Data_of { data; ends_stream } -> on_data t header data ~ends_stream
  | Fields { block; ends_stream; ends_block } ->
    on_fields t header.stream block ~ends_stream ~ends_block ~start
  | More_fields _ -> connection_error Protocol_error "CONTINUATION without HEADERS"
  | Reset code -> on_reset t header.stream code
  | Settings_of settings -> on_settings t settings
  | Ping_with data -> Ok (Outbox.add t.outbox (fun out -> Frame.ping_answered out data))
  | Window n -> on_window t header.stream n
  | Settings_acknowledged | Ping_answered | Going_away _ | Nothing -> Ok ()

(* The connection *)

type ending =
  | Unused
  | Client_left
  | Lost  (* nothing can be sent *)
  | Broken of Frame.error

let rec read_frames t =
  (* A client that takes no answers can ask no more. *)
  if Outbox.waiting t.outbox > Output.slice_size then Outbox.flush t.outbox;
  let result =
    let* start, header, payload = next_frame t in
    match
      let* frame = Frame.parse header payload in
      on_frame t header ~start frame
    with
    | Error ({ whole_connection = false; _ } as error) ->
      Streams.fail t.streams header.stream error
    | (Ok () | Error _) as result -> result
  in
  match result with
  | Ok () -> read_frames t
  | Error error -> Broken error

let preface = "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n"

let is_preface input =
  let rec agrees n =
    n = String.length preface
    || begin
      Input.ensure input (n + 1);
      Cstruct.get_char (Input.peek input) n = preface.[n] && agrees (n + 1)
    end
  in
  agrees 0

(* What a client begins with (§3.4). *)
let read_beginning t =
  let { Transport.input; _ } = t.transport in
  if not (is_preface input) then
    connection_error Protocol_error "this is not the beginning of HTTP/2"
  else begin
    Input.consume input (String.length preface);
    let* _, header, payload = next_frame t in
    let* frame = Frame.parse header payload in
    match frame with
    | Settings_of settings -> on_settings t settings
    | _ -> connection_error Protocol_error "the first frame is not SETTINGS"
  end

(* What this side begins with (§3.4). *)
let begin_connection t =
  let { Limits.streams; head_size; _ } = limits t in
  Outbox.add t.outbox (fun out ->
    Frame.settings out [ Max_concurrent_streams streams; Max_header_list_size head_size ];
    Frame.window out ~stream:0 (Frame.max_number - Frame.default_window))

let read t =
  match read_beginning t with
  | Error error -> Broken error
  | Ok () ->
    Streams.ready t.streams;
    read_frames t

let run t =
  Eio.Fiber.any
    [
      (fun () -> Eio.Promise.await (Streams.unused t.streams); Unused);
      (fun () ->
        let _ : Output.failure = Eio.Promise.await (Outbox.failed t.outbox) in
        Lost);
      (fun () ->
        match read t with
        | ending -> ending
        | exception End_of_file -> Client_left
        | exception Output.Failed _ -> Lost);
    ]

(* Says why the connection ends, and gives up the streams that are open. *)
let end_with t ending =
  let why =
    match ending with
    | Unused ->
      Streams.go_away t.streams ~why:"" No_error;
      End_of_file
    | Broken error ->
      Streams.go_away t.streams ~why:error.why error.code;
      Streams.Rules_broken error
    | Client_left | Lost -> End_of_file
  in
  Streams.abandon_all t.streams why

let serve (transport : Transport.t) =
  let { Transport.shared; sw; input; output; _ } = transport in
  let { Transport.timers; limits; _ } = shared in
  Input.allow input (Frame.header_size + Frame.max_size);
  let outbox = Outbox.create ~sw ~timers ~limit:limits.write output in
  let ending =
    Eio.Switch.run ~name:"requests" @@ fun requests ->
    let streams = Streams.create transport outbox ~requests in
    let t = { transport; outbox; decoder = Hpack.Decoder.create (); streams; used = 0 } in
    (* Before a server that stops can say so. *)
    begin_connection t;
    let ending =
      Transport.told_to_stop shared (fun () -> Streams.stop streams) (fun () -> run t)
    in
    end_with t ending;
    ending
  in
  match ending with
  | Client_left | Lost -> ()
  | Unused | Broken _ -> (
      match Timers.within timers limits.close (fun _ -> Outbox.flush outbox) with
      | Ok () -> Transport.linger transport
      | Error `Timeout | (exception Output.Failed _) -> ())
