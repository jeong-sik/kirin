type t = {
  transport : Transport.t;
  (* The client would take the end of the connection for the end of the body. *)
  mutable end_looks_whole : bool;
}

(* What becomes of the connection after a response. *)
type next =
  | Next_request
  | Close
  | Linger  (* the client may still be sending *)

(* The body of a request *)

let continue = "HTTP/1.1 100 Continue\r\n\r\n"

(* Waits until [n] bytes have arrived. [begins_at] is what had been received before
   the body. *)
let ensure_body { transport = { input; output; _ }; _ } answer ~begins_at n =
  if Input.length input < n then
    Answer.await_body answer
      ~arrived:(Input.received input - begins_at)
      ~go_ahead:(fun () -> Output.send output [ continue ])
      (fun () -> Input.ensure input n)

(* Reads what is left of the request body, so that the next request can be
   read. The result is [false] when the connection has to end instead. Meanwhile the
   text of the response may have to wait. *)
let settle ?text { transport = { shared = { timers; limits; load; _ }; _ }; _ } answer body =
  match Body.left body with
  | Some 0 -> true
  | Some _ | None ->
    let discard _ = Body.discard body ~at_most:limits.unread in
    (* A client that was not told to go on may send the body or not: nobody
       can say what its next bytes are. *)
    (not (Answer.asks_for_go_ahead answer))
    && (match
          Load.while_kept load (Option.to_list text) (fun () ->
            Timers.within timers limits.close discard)
        with
        | Ok ended -> ended
        | Error `Timeout -> false)

(* The body of a response *)

let last_chunk = "0\r\n\r\n"

(* What decides how a response is written. A client whose request could not be
   read gets what a GET would. *)
let meth_and_version = function
  | Some (version, (head : Head.t)) -> head.meth, version
  | None -> `GET, `HTTP_1_1

(* Sends a response, its head together with the first bytes of the body. The last
   [send] waits for a fiber that is still sending, sends the head if nothing
   else did, and raises when an earlier one failed, whatever the writer made of
   its exception. *)
let send_whole c answer head ~closes (response : Response.t) =
  let { Transport.output; shared; _ } = c.transport in
  let meth, version = meth_and_version head in
  let content = Response.content ~meth response in
  let framing = Response.framing version content in
  let unsent_head =
    ref [ Response.head ~meth ~version ~closes ~date:(Date.now shared.date) framing response ]
  in
  let send pieces =
    let pieces = !unsent_head @ pieces in
    unsent_head := [];
    Answer.begins answer response.status;
    c.end_looks_whole <- framing = Until_close;
    Output.send output pieces
  in
  let is_chunked = framing = Chunked in
  (match content with
   | Nothing -> send []
   | Bytes s -> send [ s ]
   | Pieces { length; write } ->
     Answer.write_body answer ~length ~await_turn:ignore write (fun piece ->
       (* A chunk without bytes would be the last one. *)
       if is_chunked && piece <> "" then
         send [ Printf.sprintf "%x\r\n" (String.length piece); piece; "\r\n" ]
       else send [ piece ]);
     send (if is_chunked then [ last_chunk ] else []));
  c.end_looks_whole <- false

(* The connection as an upgraded protocol sees it: what has been read ahead
   comes first. *)
module Upgraded = struct
  type t = Transport.t

  let read_methods = []

  let single_read { Transport.input; _ } dst =
    Input.ensure input 1;
    let n = min (Input.length input) (Cstruct.length dst) in
    Cstruct.blit (Input.peek input) 0 dst 0 n;
    Input.consume input n;
    n

  let single_write { Transport.output; _ } buffers = Output.write output buffers
  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src
  let shutdown = Transport.shutdown
end

let run_upgraded =
  let ops = Eio.Flow.Pi.two_way (module Upgraded) in
  fun (transport : Transport.t) run ->
    let { Transport.input; output; shared; _ } = transport in
    let { Transport.timers; limits; _ } = shared in
    let flow = Eio.Resource.T (transport, ops) in
    let stopping, stop = Eio.Promise.create () in
    Transport.told_to_stop shared (Eio.Promise.resolve stop) (fun () ->
      run { Response.flow; stopping; input; output; timers; limits })

(* One request *)

(* A request that is answered sooner costs nothing for {!listen_for_the_end}. *)
let seconds_before_listening = 1.

(* Stops the work on a request when its client leaves: without this, a handler
   that waits for something else would never know. The end of the connection is
   found by reading. What the client sends meanwhile stays in the input, and
   when that is full there is nothing to be found out until somebody uses it.

   The result is a function to call when the request is done. *)
let listen_for_the_end { Transport.shared; input; sw = connection; _ } ~sw ~still_ours =
  let later = ref None in
  let rec listen_later () =
    later :=
      Some
        (Timers.after shared.timers seconds_before_listening (fun () ->
           Eio.Fiber.fork_daemon ~sw (fun () -> listen (); `Stop_daemon)))
  and listen () =
    let heard = Input.read_ahead ~sw:connection input in
    if still_ours () then
      match heard with
      | `More -> listen ()
      | `Full -> listen_later ()
      | `End -> Answer.client_left sw
  in
  listen_later ();
  fun () -> Option.iter Timers.cancel !later

(* What is left of the request body would be read as the upgraded protocol. *)
exception Body_before_upgrade

let () =
  Printexc.register_printer (function
    | Body_before_upgrade -> Some "an upgrade before the body of the request was read"
    | _ -> None)

let send_response c answer version (head : Head.t) ~body ~on_upgrade (response : Response.t) =
  let wants_connection_kept = Head_text.keeps_connection version head.headers in
  match response.body with
  | Upgrade run ->
    if not (settle c answer body) then raise Body_before_upgrade;
    send_whole c answer (Some (version, head)) ~closes:false response;
    on_upgrade ();
    run_upgraded c.transport run;
    Linger
  | String _ | Stream _ ->
    let content = Response.content ~meth:head.meth response in
    let could_go_on =
      wants_connection_kept
      && (not (Response.asks_to_close response))
      && Response.framing version content <> Until_close
      && not (Transport.ends_soon c.transport.shared)
    in
    (* The writer of a streamed body may still read the body of the request. For
       any other response this is the time to find out whether the connection
       can go on, because the head says so. *)
    let streams, text =
      match content with
      | Pieces _ -> (true, None)
      | Nothing -> (false, None)
      | Bytes text -> (false, Some text)
    in
    let goes_on = could_go_on && (streams || settle ?text c answer body) in
    send_whole c answer (Some (version, head)) ~closes:(not goes_on) response;
    Answer.ends answer;
    if goes_on && ((not streams) || settle c answer body) then Next_request
    else if wants_connection_kept || Body.left body <> Some 0 then Linger
    else Close

(* Also for a response that never began. *)
let cut : Response.body -> next = function
  | Upgrade _ -> Linger
  | String _ | Stream _ -> Close

let deliver answer ~send outcome =
  Answer.deliver answer ~problem:Response.problem ~send ~cut outcome

let respond c answer version head framing =
  let { Transport.input; shared; _ } = c.transport in
  let begins_at = Input.received input - Input.length input in
  let body =
    Body.of_connection input framing ~limit:shared.limits.body_size
      ~ensure:(ensure_body c answer ~begins_at)
  in
  let is_upgraded = ref false in
  let run sw =
    let stop_listening =
      listen_for_the_end c.transport ~sw ~still_ours:(fun () -> not !is_upgraded)
    in
    let on_upgrade () = is_upgraded := true in
    Fun.protect ~finally:stop_listening (fun () ->
      deliver answer
        ~send:(send_response c answer version head ~body ~on_upgrade)
        (Answer.respond answer ~sw ~body head))
  in
  Option.value (Answer.for_client answer run) ~default:Close

(* Answers a request whose end nobody knows. *)
let refuse c answer ?head failure =
  let send response =
    send_whole c answer head ~closes:true response;
    Linger
  in
  deliver answer ~send (Error failure)

let next_request c application =
  let { Transport.input; output; shared; _ } = c.transport in
  let { Transport.timers; limits; _ } = shared in
  let start = Timers.now timers and sent_before = Output.sent output in
  let run head =
    Answer.run c.transport application ~head ~start
      ~sent:(fun () -> Output.sent output - sent_before)
      ~failure:(fun () -> Output.failure output)
  in
  match Timers.within timers limits.head (fun _ -> Head.read input) with
  | Error `Timeout -> run None (fun answer -> refuse c answer Slow_head)
  | Ok (Error e) -> run None (fun answer -> refuse c answer (Bad_head e))
  | Ok (Ok (version, head)) ->
    run (Some head) (fun answer ->
      match Framing.of_request version head.headers with
      | Error e -> refuse c answer ~head:(version, head) (Bad_framing e)
      | Ok framing -> respond c answer version head framing)
  | exception End_of_file -> Close

let rec requests c ~is_first =
  if Transport.await_first_byte c.transport ~is_first then begin
    let { Transport.shared; peer; _ } = c.transport in
    let next = ref Close in
    shared.for_request ~peer (fun application -> next := next_request c application);
    match !next with
    | Next_request -> requests c ~is_first:false
    | Close -> ()
    | Linger -> Transport.linger c.transport
  end

let serve transport ~reset =
  let c = { transport; end_looks_whole = false } in
  (* Also when the server is cancelled while the body is on its way. *)
  Fun.protect
    ~finally:(fun () -> if c.end_looks_whole then reset ())
    (fun () -> requests c ~is_first:true)
