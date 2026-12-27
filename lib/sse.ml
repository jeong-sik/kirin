module Timers = Kirin_http.Timers

type event = {
  event : string option;
  data : string;
  id : string option;
  retry : int option;
}

(* A field takes one line, and an empty line ends the event. So CR and LF in
   [event] or [id] would begin another field: more data, or an event of another
   name. And browsers ignore an [id] with NUL. The functions below refuse all
   that, and [event] is private in the interface: nothing is left to be checked
   when an event is sent, perhaps to many clients. *)
let refuse ~fn ~field forbidden value =
  if String.exists (String.contains forbidden) value then
    invalid_arg (Printf.sprintf "Sse.%s: a character that the %s cannot have" fn field)

let data d = { event = None; data = d; id = None; retry = None }

let event name d =
  refuse ~fn:"event" ~field:"name" "\r\n" name;
  { (data d) with event = Some name }

let with_id id e =
  refuse ~fn:"with_id" ~field:"id" "\r\n\000" id;
  { e with id = Some id }

let with_retry ms e =
  if ms < 0 then invalid_arg "Sse.with_retry: a negative time";
  { e with retry = Some ms }

(* The lines of [s], which end with CR, LF or CRLF. An empty [s] has one. *)
let lines s =
  let buf = Buffer.create (String.length s) in
  let acc = ref [] in
  let flush () = acc := Buffer.contents buf :: !acc; Buffer.clear buf in
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    let c = s.[!i] in
    if c = '\r' then begin
      flush ();
      (* CRLF is one break, not two. *)
      if !i + 1 < n && s.[!i + 1] = '\n' then incr i;
      incr i
    end else if c = '\n' then begin
      flush ();
      incr i
    end else begin
      Buffer.add_char buf c;
      incr i
    end
  done;
  flush ();
  List.rev !acc

let add_field buf name value =
  Buffer.add_string buf name;
  Buffer.add_string buf ": ";
  Buffer.add_string buf value;
  Buffer.add_char buf '\n'

let add buf e =
  Option.iter (add_field buf "event") e.event;
  List.iter (add_field buf "data") (lines e.data);
  Option.iter (add_field buf "id") e.id;
  Option.iter (fun ms -> add_field buf "retry" (string_of_int ms)) e.retry;
  Buffer.add_char buf '\n'

(* Without data there is no event: this only tells the browser its last id. By
   the standard, that is, and in Chrome. Firefox and Safari take an id only from
   an event. *)
let add_id buf id =
  add_field buf "id" id;
  Buffer.add_char buf '\n'

(* A client that has got all of [events] has reached [id]. *)
let rec add_all_with_id buf id = function
  | [] -> add_id buf id
  | [ last ] -> add buf { last with id = Some id }
  | e :: rest -> add buf e; add_all_with_id buf id rest

let written add x =
  let buf = Buffer.create 64 in
  add buf x;
  Buffer.contents buf

let encode = written add

(* Responses *)

let default_heartbeat = 15.
let comment = ":\n\n"

(* A proxy such as nginx would keep the events back until it has enough. *)
let headers =
  Http.Header.of_list
    [ "content-type", "text/event-stream"; "cache-control", "no-cache"; "x-accel-buffering", "no" ]

type never = |

(* [run send], with [heartbeat ()] sent whenever nothing else was for [seconds]. *)
let with_heartbeat timers ~seconds ~heartbeat send run =
  let limit = ref None in
  let send text =
    send text;
    Option.iter (fun limit -> Timers.set limit seconds) !limit
  in
  let rec keep_alive () =
    match
      Timers.within timers seconds (fun this ->
        limit := Some this;
        (Eio.Fiber.await_cancel () : never))
    with
    | Ok (_ : never) -> .
    | Error `Timeout ->
      send (heartbeat ());
      keep_alive ()
  in
  Eio.Fiber.first
    (fun () ->
      run send;
      (* Waits for a heartbeat that is on its way: nothing could follow half of
         one. *)
      send "")
    keep_alive

let respond ~seconds ~heartbeat run =
  if not (seconds > 0.) then invalid_arg "Sse: the time between heartbeats must be positive";
  let write { Response.send; stopping; timers; _ } =
    (* The browser takes the stream for open when the head arrives, and the
       first event may be far off. *)
    send "";
    match timers with
    | None -> run ~stopping send
    | Some timers -> with_heartbeat timers ~seconds ~heartbeat send (run ~stopping)
  in
  { Response.status = `OK; headers; body = Stream { length = None; write } }

let stream ?(heartbeat = default_heartbeat) write =
  respond ~seconds:heartbeat
    ~heartbeat:(fun () -> comment)
    (fun ~stopping:_ send -> write (fun e -> send (encode e)))

let last_event_id req = Request.header "last-event-id" req

(* Events that are there at the same time are sent together, up to about so
   many bytes. *)
let batch_size = 16 * 1024

let follow ?(heartbeat = default_heartbeat) ?recent ~snapshot ~event hub req =
  (* The client has everything up to here that is for it. A heartbeat says so:
     otherwise a client that gets few of the messages would come back from far
     behind. *)
  let reached = ref "" in
  let respond start =
    respond ~seconds:heartbeat ~heartbeat:(fun () -> written add_id !reached)
    @@ fun ~stopping send ->
    let text = Buffer.create 256 in
    let send_up_to subscription =
      let events = Buffer.contents text in
      Buffer.clear text;
      if events <> "" then send events;
      reached := Hub.position subscription
    in
    let rec begin_anew () =
      let subscription = Hub.subscribe ?recent hub in
      let state = snapshot () in
      add_all_with_id text (Hub.position subscription) state;
      send_up_to subscription;
      go_on subscription (Hub.poll subscription)
    and go_on subscription (news : _ Hub.news option) =
      match news with
      | Some (Message message) ->
        let id = Hub.position subscription in
        Option.iter (fun e -> add text { e with id = Some id }) (event message);
        if Buffer.length text >= batch_size then send_up_to subscription;
        if not (Eio.Promise.is_resolved stopping) then go_on subscription (Hub.poll subscription)
      | Some (Missed _) -> begin_anew ()
      | Some Closed -> send_up_to subscription
      | None -> (
        send_up_to subscription;
        match
          Eio.Fiber.first
            (fun () -> Some (Hub.next subscription))
            (fun () -> Eio.Promise.await stopping; None)
        with
        | Some _ as news -> go_on subscription news
        | None -> ())
    in
    match start with
    | None -> begin_anew ()
    | Some (subscription, news) -> go_on subscription news
  in
  match Option.bind (last_event_id req) (Hub.resume hub) with
  | None -> respond None
  | Some subscription -> (
    match Hub.poll subscription with
    | Some Closed -> Response.empty `No_content
    | news -> respond (Some (subscription, news)))
