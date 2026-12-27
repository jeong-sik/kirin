(* See {!charge}. A client that gives up all of its streams must not come near it. *)
let burst { Limits.streams; _ } = max 1000 (2 * streams)
let per_second = 100.

(* The last [most] streams that this side has ended. *)
module Ended_here = struct
  type t = { most : int; ids : (int, unit) Hashtbl.t; in_order : int Queue.t }

  let create ~most = { most; ids = Hashtbl.create 16; in_order = Queue.create () }
  let mem t id = Hashtbl.mem t.ids id

  let add t id =
    if Queue.length t.in_order = t.most then Hashtbl.remove t.ids (Queue.take t.in_order);
    Hashtbl.replace t.ids id ();
    Queue.add id t.in_order
end

type stream = {
  id : int;
  out : Outbox.stream;
  inbox : Inbox.t;
  (* For the work on the request, while there is something to cancel. *)
  mutable sw : Eio.Switch.t option;
  mutable is_gone : bool;  (* no longer in the table *)
}

type t = {
  transport : Transport.t;
  outbox : Outbox.t;
  requests : Eio.Switch.t;
  streams : (int, stream) Hashtbl.t;  (* the ones without a whole response *)
  ended_here : Ended_here.t;
  unused : unit Eio.Promise.t;
  idle : Timers.limit;  (* resolves [unused]. It stands still while a stream is open. *)
  mutable last_seen : int;  (* the last stream that the client has opened *)
  mutable last_served : int;
  mutable fibers : int;  (* A handler may still clean up after its stream. *)
  mutable has_announced_end : bool;
  mutable is_stopping : bool;  (* only finishes the streams that it has *)
  mutable paid_until : float;  (* what counts for [burst], as a time *)
}

let create (transport : Transport.t) outbox ~requests =
  let { Transport.timers; limits; _ } = transport.shared in
  let unused, set_unused = Eio.Promise.create () in
  let idle = Timers.after timers limits.head (Eio.Promise.resolve set_unused) in
  Eio.Switch.on_release requests (fun () -> Timers.cancel idle);
  {
    transport;
    outbox;
    requests;
    streams = Hashtbl.create 16;
    (* While a frame of the client is on its way, not many more can end than were open. *)
    ended_here = Ended_here.create ~most:(burst limits);
    unused;
    idle;
    last_seen = 0;
    last_served = 0;
    fibers = 0;
    has_announced_end = false;
    is_stopping = false;
    paid_until = 0.;
  }

let unused t = t.unused
let inbox stream = stream.inbox
let out stream = stream.out
let limits t = t.transport.shared.limits

(* A connection without a stream *)

let ready t = Timers.set t.idle (limits t).idle

let rest t =
  let { Transport.is_finishing; limits; _ } = t.transport.shared in
  if is_finishing then Timers.expire t.idle
  else Timers.set t.idle (if t.has_announced_end then limits.close else limits.idle)

let send_going_away t ~last ~why code =
  Outbox.add t.outbox (fun out -> Frame.going_away out ~last ~why code)

let go_away t ~why code = send_going_away t ~last:t.last_served ~why code

(* Asks the client to send its next requests on another connection. Those on their way are
   served, so no stream is named as the last one (§6.8). *)
let announce_end t =
  if not (t.has_announced_end || t.is_stopping) then begin
    t.has_announced_end <- true;
    send_going_away t ~last:Frame.max_number ~why:"" No_error
  end

(* Finishes the streams that are open, and opens no others. *)
let stop_now t =
  if Hashtbl.length t.streams = 0 then Timers.expire t.idle
  else begin
    t.is_stopping <- true;
    go_away t ~why:"" No_error
  end

let stop t =
  if t.last_seen > 0 then stop_now t
  else begin
    (* The first requests of a new connection are probably on their way. *)
    announce_end t;
    let { Transport.timers; limits; _ } = t.transport.shared in
    let limit = Timers.after timers limits.close (fun () -> stop_now t) in
    Eio.Switch.on_release t.requests (fun () -> Timers.cancel limit)
  end

(* The end of a stream *)

type state =
  | Idle
  | Open of stream
  | Ended_here
  | Closed

let is_from_client id = id land 1 = 1

(* Whether both sides have said that they are done (§5.1). A client has the end of a response
   before the fiber of the request gets to {!close}. The stream is closed for it, so it has to
   be closed for this side too. *)
let is_done stream = Outbox.has_ended stream.out && Inbox.is_finished stream.inbox

let state t id =
  match Hashtbl.find_opt t.streams id with
  | Some stream when not (is_done stream) -> Open stream
  | Some _ | None ->
    if id > t.last_seen || not (is_from_client id) then Idle
    else if Ended_here.mem t.ended_here id then Ended_here
    else Closed

(* What somebody gets who still sends on a stream. *)
exception Response_is_over
exception Reset_by_client of Frame.code
exception Rules_broken of Frame.error

let () =
  Printexc.register_printer (function
    | Response_is_over -> Some "HTTP/2: the response is over"
    | Reset_by_client code ->
      Some (Format.asprintf "HTTP/2: the client has reset the stream: %a" Frame.pp_code code)
    | Rules_broken { code; why; _ } ->
      Some
        (Format.asprintf "HTTP/2: the client has broken the rules: %s (%a)" why Frame.pp_code
           code)
    | _ -> None)

let reset t id code =
  Outbox.add t.outbox (fun out -> Frame.reset out ~stream:id code);
  Ended_here.add t.ended_here id

(* A fiber may outlive its request. It must not send anything for a stream that is closed,
   and to read the body is to open the window. *)
let remove t stream why =
  stream.is_gone <- true;
  Outbox.close stream.out (Lost why);
  Outbox.forget stream.out;
  Inbox.cut stream.inbox;
  Hashtbl.remove t.streams stream.id;
  if Hashtbl.length t.streams = 0 then rest t

(* The response is over. If the stream is not, [code] tells the client why it ends. With
   [No_error] that is a whole response before the end of the request: nobody needs the rest
   of it (§8.1). *)
let close t stream code =
  if not stream.is_gone then begin
    remove t stream Response_is_over;
    if not (is_done stream) then reset t stream.id code
  end

(* Ends the work on a request, because the client cannot get the response any more. *)
let abandon t stream why =
  remove t stream why;
  Option.iter Answer.client_left stream.sw

let abandon_all t why =
  let streams = Hashtbl.fold (fun _ stream streams -> stream :: streams) t.streams [] in
  List.iter (fun stream -> abandon t stream why) streams

let charge t =
  let now = Timers.now t.transport.shared.timers in
  t.paid_until <- Float.max t.paid_until now +. (1. /. per_second);
  if t.paid_until <= now +. (float_of_int (burst (limits t)) /. per_second) then Ok ()
  else
    Error
      {
        Frame.whole_connection = true;
        code = Enhance_your_calm;
        why = "too many streams that were reset, refused or wrong, or frames without content";
      }

let given_up t stream code =
  abandon t stream (Reset_by_client code);
  charge t

let fail t id (error : Frame.error) =
  match state t id with
  | Idle -> Error { error with whole_connection = true }
  | Open stream ->
    abandon t stream (Rules_broken error);
    reset t id error.code;
    charge t
  | Closed ->
    reset t id error.code;
    charge t
  | Ended_here -> Ok ()

(* The response *)

let problem (response : Response.t) =
  match response.body with
  | Upgrade _ -> Some "HTTP/2 has no upgrades"
  | String _ | Stream _ -> Response.problem response

(* Sends a response. The head waits for the first bytes of the body: a writer that fails
   before them gets another response. When the stream is going to end with an error, no frame
   says that this is the end. *)
let send_whole t stream answer ~meth ~(code : Frame.code) (response : Response.t) =
  let { Transport.date; _ } as shared = t.transport.shared in
  if Transport.ends_soon shared || Response.asks_to_close response then announce_end t;
  let fields =
    Field_section.response response.status
      (Response.fields ~meth ~date:(Date.now date) response)
  in
  let has_begun = ref false in
  let send_head ~ends =
    has_begun := true;
    Answer.begins answer response.status;
    Outbox.head stream.out ~ends fields
  in
  let send ~ends piece =
    if not !has_begun then send_head ~ends:false;
    Outbox.send stream.out ~ends piece
  in
  let await_turn () =
    (* The client may want to see the head before it lets more come. *)
    if not (!has_begun || Outbox.is_its_turn stream.out) then send_head ~ends:false;
    Outbox.await_turn stream.out
  in
  let ends = code = No_error in
  (match Response.content ~meth response with
   | Nothing | Bytes "" ->
     send_head ~ends;
     Outbox.flush t.outbox
   | Bytes data -> send ~ends data
   | Pieces { length; write } ->
     Answer.write_body answer ~length ~await_turn write (send ~ends:false);
     send ~ends "");
  code

(* A response of which only a part was sent, or nothing. *)
let cut stream (_ : Response.body) : Frame.code =
  match Outbox.failure stream.out with
  | Some Stalled -> Cancel
  | Some (Lost _ | Interrupted) | None -> Internal_error

(* The request *)

type refusal = {
  head : Head.t option;
  failure : Application.failure;
  code : Frame.code;  (* for the end of the stream *)
}

(* The head and the length of the body, which may be unknown. Only a request that breaks the
   rules of HTTP/2 itself is malformed. Its stream has to end with an error, and may have a
   response before that (§8.1.1). *)
let understand fields ~ends_stream =
  let malformed ?head failure = Error { head; failure; code = Protocol_error } in
  let refused failure = Error { head = None; failure; code = No_error } in
  match Option.map Head.of_fields fields with
  | None -> refused (Bad_head Fields_too_long)
  | Some (Error (Malformed _ as e)) -> malformed (Bad_head e)
  | Some (Error e) -> refused (Bad_head e)
  | Some (Ok head) -> (
      match Framing.length head.headers with
      | Error e -> malformed ~head (Bad_framing e)
      | Ok (Some length) when ends_stream && length > 0 -> malformed ~head (Bad_body Cut_short)
      | Ok length -> Ok (head, if ends_stream then Some 0 else length))

let body_of t stream answer =
  let go_ahead () =
    Outbox.head stream.out ~ends:false (Field_section.response `Continue [])
  in
  let ensure () =
    Answer.await_body answer ~arrived:(Inbox.received stream.inbox) ~go_ahead (fun () ->
      Inbox.await stream.inbox)
  in
  Inbox.body stream.inbox ~ensure ~limit:(limits t).body_size

let respond t stream answer request ~sw =
  let deliver ~meth ~code outcome =
    Answer.deliver answer ~problem
      ~send:(send_whole t stream answer ~meth ~code)
      ~cut:(cut stream) outcome
  in
  match request with
  | Ok ((head : Head.t), _) ->
    deliver ~meth:head.meth ~code:No_error
      (Answer.respond answer ~sw ~body:(body_of t stream answer) head)
  | Error { head; failure; code } ->
    let meth = Option.fold head ~none:`GET ~some:(fun (head : Head.t) -> head.meth) in
    deliver ~meth ~code (Error failure)

let answer t stream request ~start =
  let { Transport.shared; peer; _ } = t.transport in
  let head =
    match request with
    | Ok (head, _) -> Some head
    | Error { head; _ } -> head
  in
  let run answer sw =
    stream.sw <- Some sw;
    Fun.protect
      ~finally:(fun () -> stream.sw <- None)
      (fun () ->
        if stream.is_gone then Answer.client_left sw;
        Eio.Fiber.check ();
        respond t stream answer request ~sw)
  in
  shared.for_request ~peer (fun application ->
    Answer.run t.transport application ~head ~start
      ~sent:(fun () -> Outbox.sent stream.out)
      ~failure:(fun () -> Outbox.failure stream.out)
      (fun answer -> Option.iter (close t stream) (Answer.for_client answer (run answer))))

let is_full t =
  let { Limits.streams; _ } = limits t in
  let count _ stream n = if is_done stream then n else n + 1 in
  t.fibers >= 2 * streams
  || (Hashtbl.length t.streams >= streams && Hashtbl.fold count t.streams 0 >= streams)

let has_no_room t =
  t.is_stopping
  || Eio.Promise.is_resolved t.unused
  || is_full t
  || Load.is_swamped t.transport.shared.load

let serve t id fields ~ends_stream ~start =
  t.last_seen <- id;
  if has_no_room t then begin
    reset t id Refused_stream;
    charge t
  end
  else begin
    let request = understand fields ~ends_stream in
    let inbox =
      Inbox.create ~window:(limits t).window
        ~length:(match request with Ok (_, length) -> length | Error _ -> None)
        ~give:(fun n -> Outbox.add t.outbox (fun out -> Frame.window out ~stream:id n))
    in
    let ( let* ) = Result.bind in
    let* () = if ends_stream then Inbox.finish inbox else Ok () in
    let stream =
      { id; out = Outbox.open_stream t.outbox id; inbox; sw = None; is_gone = false }
    in
    Hashtbl.replace t.streams id stream;
    Timers.set t.idle infinity;
    t.last_served <- id;
    t.fibers <- t.fibers + 1;
    Eio.Fiber.fork ~sw:t.requests (fun () ->
      Fun.protect
        ~finally:(fun () -> t.fibers <- t.fibers - 1)
        (fun () -> answer t stream request ~start));
    match request with
    | Error { code; _ } when code <> No_error -> charge t
    | Ok _ | Error _ -> Ok ()
  end
