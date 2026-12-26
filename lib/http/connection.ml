type time = {
  set : float -> unit;
  inside : 'a. (time -> 'a) -> ('a, [ `Timeout ]) result;
}

let rec no_limit = { set = ignore; inside = (fun fn -> Ok (fn no_limit)) }

type request = {
  head : Head.t;
  target : Target.t;
  body : Body.t;
  peer : Eio.Net.Sockaddr.stream;
  time : time;
  fork : 'a. (unit -> 'a) -> 'a Eio.Promise.or_exn;
  timers : Timers.t option;
}

type failure =
  | Bad_head of Head.error
  | Bad_framing of Framing.error
  | Slow_head
  | Bad_body of Body.error
  | Slow_handler
  | Raised of exn * Printexc.raw_backtrace
  | Bad_response of string

let pp_failure ppf = function
  | Bad_head e -> Head.pp_error ppf e
  | Bad_framing e -> Framing.pp_error ppf e
  | Slow_head -> Format.pp_print_string ppf "the head of the request did not arrive in time"
  | Bad_body e -> Body.pp_error ppf e
  | Slow_handler -> Format.pp_print_string ppf "the handler took too long"
  | Raised (exn, _) -> Format.pp_print_string ppf (Printexc.to_string exn)
  | Bad_response why -> Format.fprintf ppf "the response cannot be sent: %s" why

let failure_status : failure -> Http.Status.t = function
  | Bad_head e -> Head.error_status e
  | Bad_framing e -> Framing.error_status e
  | Slow_head -> `Request_timeout
  | Bad_body e -> Body.error_status e
  | Slow_handler -> `Gateway_timeout
  | Raised _ | Bad_response _ -> `Internal_server_error

type trouble =
  | Not_taken of Output.failure
  | Writer_failed of failure
  | Upgraded_failed of failure
  | No_failure_response of failure

let pp_trouble ppf = function
  | Not_taken failure -> Output.pp_failure ppf failure
  | Writer_failed failure | Upgraded_failed failure -> pp_failure ppf failure
  | No_failure_response failure ->
    Format.fprintf ppf "no response from on_failure: %a" pp_failure failure

type application = {
  respond : request -> Response.t;
  on_failure : Head.t option -> failure -> Response.t;
  report : Head.t option -> trouble -> unit;
}

type shared = {
  application : application;
  limits : Limits.t;
  timers : Timers.t;
  slices : Slices.t;
  date : Date.clock;
  leaving : unit Eio.Promise.t;
  mutable is_finishing : bool;
  (* What to call when the server stops, for the connections that would go on
     as they are. *)
  to_tell : (unit -> unit) Lwt_dllist.t;
}

(* A limit ends up to a tick late. A tenth is not much for the shortest one,
   and nobody notices a second. *)
let tick_for limits =
  let shortest = 0.01 and longest = 1. in
  Float.min longest (Float.max shortest (Limits.shortest_time limits /. 10.))

let share ~sw ~limits ~leaving ~clock ~mono_clock application =
  {
    application;
    limits;
    timers = Timers.create ~sw ~tick:(tick_for limits) mono_clock;
    slices = Output.slices ();
    date = Date.clock clock;
    leaving;
    is_finishing = false;
    to_tell = Lwt_dllist.create ();
  }

(* Whether a connection ends with its next response. This looks at the promise that
   handlers can look at too: a fiber that passed the news on would run some time
   after a handler that has it already. *)
let ends_soon shared = shared.is_finishing || Eio.Promise.is_resolved shared.leaving

let finish shared =
  shared.is_finishing <- true;
  Lwt_dllist.iter_l (fun tell -> tell ()) shared.to_tell

(* [fn ()]. When the server stops meanwhile, or is stopping already, this calls
   [tell], which must not wait. *)
let told_to_stop shared tell fn =
  if shared.is_finishing then tell ();
  let place = Lwt_dllist.add_r tell shared.to_tell in
  Fun.protect ~finally:(fun () -> Lwt_dllist.remove place) fn

type t = {
  shared : shared;
  peer : Eio.Net.Sockaddr.stream;
  sw : Eio.Switch.t;  (* of the connection *)
  flow : Eio.Flow.two_way_ty Eio.Resource.t;
  input : Input.t;
  output : Output.t;
  (* A part of the response to the current request may have left. *)
  mutable begun : bool;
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

type waiting_for_body = {
  mutable asks_for_go_ahead : bool;  (* the client waits for [100 Continue], and has not got it *)
  mutable handler_time : Timers.limit option;
  mutable waited : float;  (* seconds *)
  begins_at : int;  (* what had been received before the body *)
}

(* Waits until [n] bytes have arrived. The handler's time stands still
   meanwhile: it cannot help it that the client is slow. *)
let ensure_body c waiting n =
  if Input.length c.input < n then begin
    (* Behind the head of the response it would be a part of the body. *)
    if waiting.asks_for_go_ahead && not c.begun then begin
      waiting.asks_for_go_ahead <- false;
      try Output.send c.output [ continue ]
      with Output.Failed _ -> raise (Body.Failed Cut_short)
    end;
    let { timers; limits; _ } = c.shared in
    let wait () =
      let arrived = Input.received c.input - waiting.begins_at in
      let earned = float_of_int arrived /. float_of_int limits.body_rate in
      let start = Timers.now timers in
      Fun.protect
        ~finally:(fun () -> waiting.waited <- waiting.waited +. Timers.now timers -. start)
        (fun () ->
          match
            Timers.within timers (limits.body +. earned -. waiting.waited) (fun _ ->
              Input.ensure c.input n)
          with
          | Ok () -> ()
          | Error `Timeout -> raise (Body.Failed Timed_out))
    in
    match waiting.handler_time with
    | Some limit -> Timers.paused limit wait
    | None -> wait ()
  end

(* Reads what is left of the request body, so that the next request can be
   read. The result is [false] when the connection has to end instead. *)
let settle c waiting body =
  match Body.left body with
  | Some 0 -> true
  | Some _ | None ->
    (* A client that was not told to go on may send the body or not: nobody
       can say what its next bytes are. *)
    (not waiting.asks_for_go_ahead)
    && (match
          Timers.within c.shared.timers c.shared.limits.close (fun _ ->
            Body.discard body ~at_most:c.shared.limits.unread)
        with
        | Ok ended -> ended
        | Error `Timeout -> false)

(* The body of a response *)

exception Wrong_length of { declared : int; written : int }

let () =
  Printexc.register_printer (function
    | Wrong_length { declared; written } ->
      Some (Printf.sprintf "the body has %d bytes but declares a length of %d" written declared)
    | _ -> None)

(* Runs the writer of a streamed body. A fiber may outlive it and still hold
   [send]: its bytes would land inside the next response. *)
let run_writer c write send =
  let ended = ref false in
  let send chunk =
    if !ended then invalid_arg "Response body: send called after the body ended";
    send chunk
  in
  let stopping, stop = Eio.Promise.create () in
  told_to_stop c.shared (Eio.Promise.resolve stop) (fun () ->
    Fun.protect
      ~finally:(fun () -> ended := true)
      (fun () -> write { Response.send; stopping; timers = Some c.shared.timers }))

let last_chunk = "0\r\n\r\n"

(* What decides how a response is written. A client whose request could not be
   read gets what a GET would. *)
let meth_and_version = function
  | Some (head : Head.t) -> head.meth, head.version
  | None -> `GET, `HTTP_1_1

(* Sends a response, its head together with the first bytes of the body. The last
   [send] waits for a fiber that is still sending, sends the head if nothing
   else did, and raises when an earlier one failed, whatever the writer made of
   its exception. *)
let send_whole c head ~closes (response : Response.t) =
  let meth, version = meth_and_version head in
  let framing = Response.framing ~meth ~version response in
  let unsent_head =
    ref
      [ Response.head ~meth ~version ~closes ~date:(Date.now c.shared.date) framing response ]
  in
  let send pieces =
    let pieces = !unsent_head @ pieces in
    unsent_head := [];
    c.begun <- true;
    c.end_looks_whole <- framing = Until_close;
    Output.send c.output pieces
  in
  (match framing, response.body with
   | No_content, (String _ | Stream _ | Upgrade _) | _, Upgrade _ -> send []
   | (Sized _ | Chunked | Until_close), String s -> send [ s ]
   | Sized declared, Stream { write; length = _ } ->
     let written = ref 0 in
     let check ok = if not ok then raise (Wrong_length { declared; written = !written }) in
     run_writer c write (fun chunk ->
       written := !written + String.length chunk;
       check (!written <= declared);
       send [ chunk ]);
     check (!written = declared);
     send []
   | Until_close, Stream { write; length = _ } ->
     run_writer c write (fun chunk -> send [ chunk ]);
     send []
   | Chunked, Stream { write; length = _ } ->
     run_writer c write (function
       (* A chunk without bytes would be the last one. *)
       | "" -> send []
       | chunk -> send [ Printf.sprintf "%x\r\n" (String.length chunk); chunk; "\r\n" ]);
     send [ last_chunk ]);
  c.end_looks_whole <- false

let streams (framing : Response.framing) (response : Response.t) =
  match framing, response.body with
  | (Sized _ | Chunked | Until_close), Stream _ -> true
  | No_content, _ | _, (String _ | Upgrade _) -> false

(* The connection as an upgraded protocol sees it: what has been read ahead
   comes first. *)
module Upgraded = struct
  type nonrec t = t

  let read_methods = []

  let single_read c dst =
    Input.ensure c.input 1;
    let n = min (Input.length c.input) (Cstruct.length dst) in
    Cstruct.blit (Input.peek c.input) 0 dst 0 n;
    Input.consume c.input n;
    n

  let single_write c buffers = Output.write c.output buffers
  let copy c ~src = Eio.Flow.Pi.simple_copy ~single_write c ~src
  let shutdown c how = Eio.Flow.shutdown c.flow how
end

let run_upgraded =
  let ops = Eio.Flow.Pi.two_way (module Upgraded) in
  fun c run ->
    let { input; output; shared = { timers; limits; _ }; _ } = c in
    let flow = Eio.Resource.T (c, ops) in
    let stopping, stop = Eio.Promise.create () in
    told_to_stop c.shared (Eio.Promise.resolve stop) (fun () ->
      run { Response.flow; stopping; input; output; timers; limits })

(* One request *)

(* The client has closed the connection. Fails the switch of its request. *)
exception Client_left

(* A request that is answered sooner costs nothing for {!listen_for_the_end}. *)
let seconds_before_listening = 1.

(* Stops the work on a request when its client leaves: without this, a handler
   that waits for something else would never know. The end of the connection is
   found by reading. What the client sends meanwhile stays in [c.input], and
   when that is full there is nothing to be found out until somebody uses it.

   The result is a function to call when the request is done. *)
let listen_for_the_end c ~sw ~still_ours =
  let { timers; _ } = c.shared in
  let later = ref None in
  let rec listen_later () =
    later :=
      Some
        (Timers.after timers seconds_before_listening (fun () ->
           Eio.Fiber.fork_daemon ~sw (fun () -> listen (); `Stop_daemon)))
  and listen () =
    let heard = Input.read_ahead ~sw:c.sw c.input in
    if still_ours () then
      match heard with
      | `More -> listen ()
      | `Full -> listen_later ()
      | `End -> Eio.Switch.fail sw Client_left
  in
  listen_later ();
  fun () -> Option.iter Timers.cancel !later

let failure_of exn backtrace =
  match exn with
  | Body.Failed e -> Bad_body e
  | exn -> Raised (exn, backtrace)

(* What an exception means. When the client has left or the server stops, [exn]
   follows from that, and this raises [Cancelled] again. [exn] itself does not
   tell: [Cancelled] also comes out of other work that a handler waits for. *)
let own_failure exn =
  let backtrace = Printexc.get_raw_backtrace () in
  Eio.Fiber.check ();
  failure_of exn backtrace

let status_alone status = { Response.status; headers = Http.Header.init (); body = String "" }

(* Answers a request with the first of these that can be sent: the response of
   its handler, the one [on_failure] has for its failure, the status alone.
   [send] sends one, and says what becomes of the connection. *)
let deliver c ~head ~send outcome =
  let { on_failure; report; _ } = c.shared.application in
  (* [Error failure] when nothing was sent. *)
  let attempt response =
    match Response.problem response with
    | Some why -> Error (Bad_response why)
    | None -> (
        match send response with
        | next -> Ok next
        | exception exn -> (
            let failure = own_failure exn in
            let cut trouble =
              report head trouble;
              match response.body with
              | Upgrade _ -> Ok Linger
              | String _ | Stream _ -> Ok Close
            in
            match response.body, Output.failure c.output, exn with
            | _, Some not_taken, Output.Failed _ -> cut (Not_taken not_taken)
            | (String _ | Stream _), Some ((Stalled | Lost _) as not_taken), _ ->
              cut (Not_taken not_taken)
            (* The writer failed while another of its fibers was sending. *)
            | (String _ | Stream _), Some Interrupted, _ -> cut (Writer_failed failure)
            | (String _ | Stream _), None, _ when c.begun -> cut (Writer_failed failure)
            | Upgrade _, Some _, _ -> cut (Upgraded_failed failure)
            | Upgrade _, None, _ when c.begun -> cut (Upgraded_failed failure)
            | (String _ | Stream _ | Upgrade _), None, _ -> Error failure))
  in
  let send_status_alone failure trouble =
    report head (No_failure_response trouble);
    match attempt (status_alone (failure_status failure)) with
    | Ok next -> next
    | Error _ -> Close
  in
  let send_failure failure =
    match on_failure head failure with
    | exception exn -> send_status_alone failure (own_failure exn)
    | response -> (
        match attempt response with
        | Ok next -> next
        | Error trouble -> send_status_alone failure trouble)
  in
  match outcome with
  | Error failure -> send_failure failure
  | Ok response -> (
      match attempt response with
      | Ok next -> next
      | Error failure -> send_failure failure)

(* The time of [limit]. Waiting for the body stops only the limit that runs, so
   [waiting] has to know which one that is. *)
let rec time_of waiting limit =
  waiting.handler_time <- Some limit;
  let inside fn =
    Fun.protect
      (fun () -> Timers.inside limit (fun inner -> fn (time_of waiting inner)))
      ~finally:(fun () -> waiting.handler_time <- Some limit)
  in
  { set = Timers.set limit; inside }

(* [fn ()] in a fiber of its own, until [sw] ends. An exception that failed the
   switch would end the request, whatever the handler thinks of it. *)
let fork ~sw fn =
  let result, finish = Eio.Promise.create () in
  Eio.Fiber.fork_daemon ~sw (fun () ->
    Eio.Promise.resolve finish (match fn () with value -> Ok value | exception exn -> Error exn);
    `Stop_daemon);
  result

let handle c ~sw ~head ~target ~body waiting =
  let { timers; limits; application; _ } = c.shared in
  let call limit =
    application.respond
      {
        head;
        target;
        body;
        peer = c.peer;
        time = time_of waiting limit;
        fork = (fun fn -> fork ~sw fn);
        timers = Some timers;
      }
  in
  match Timers.within timers limits.handler call with
  | Ok response -> Ok response
  | Error `Timeout -> Error Slow_handler
  | exception exn -> Error (own_failure exn)

(* What is left of the request body would be read as the upgraded protocol. *)
exception Body_before_upgrade

let () =
  Printexc.register_printer (function
    | Body_before_upgrade -> Some "an upgrade before the body of the request was read"
    | _ -> None)

let send_response c ~(head : Head.t) ~body ~on_upgrade waiting (response : Response.t) =
  match response.body with
  | Upgrade run ->
    if not (settle c waiting body) then raise Body_before_upgrade;
    send_whole c (Some head) ~closes:false response;
    on_upgrade ();
    run_upgraded c run;
    Linger
  | String _ | Stream _ ->
    let framing = Response.framing ~meth:head.meth ~version:head.version response in
    let could_go_on =
      Head.wants_connection_kept head
      && (not (Response.asks_to_close response))
      && framing <> Until_close
      && not (ends_soon c.shared)
    in
    (* The writer of a streamed body may still read the body of the request. For
       any other response this is the time to find out whether the connection
       can go on, because the head says so. *)
    let streams = streams framing response in
    let goes_on = could_go_on && (streams || settle c waiting body) in
    send_whole c (Some head) ~closes:(not goes_on) response;
    if goes_on && ((not streams) || settle c waiting body) then Next_request
    else if Head.wants_connection_kept head || Body.left body <> Some 0 then Linger
    else Close

let respond c (head : Head.t) framing =
  let waiting =
    {
      asks_for_go_ahead = Head.expects_continue head;
      handler_time = None;
      waited = 0.;
      begins_at = Input.received c.input - Input.length c.input;
    }
  in
  let body =
    Body.of_connection c.input framing ~limit:c.shared.limits.body_size
      ~ensure:(ensure_body c waiting)
  in
  let is_upgraded = ref false in
  let run sw =
    let stop_listening = listen_for_the_end c ~sw ~still_ours:(fun () -> not !is_upgraded) in
    Fun.protect ~finally:stop_listening (fun () ->
      deliver c ~head:(Some head)
        ~send:
          (send_response c ~head ~body waiting ~on_upgrade:(fun () -> is_upgraded := true))
        (match head.target with
         | Whole_server -> Ok (status_alone `OK)
         | Resource target -> handle c ~sw ~head ~target ~body waiting))
  in
  match Eio.Switch.run ~name:"request" run with
  | next -> next
  | exception Client_left -> Close

(* Answers a request whose end nobody knows. *)
let refuse c ?head failure =
  let send response =
    send_whole c head ~closes:true response;
    Linger
  in
  deliver c ~head ~send (Error failure)

(* The connection *)

(* The end of a connection that a client may still be sending on. Closing it now
   would make the operating system answer the next bytes with a reset, and the
   client would lose the response it has not read yet (RFC 9112 §9.6). *)
let linger c =
  let drop_everything () =
    while true do
      Input.consume c.input (Input.length c.input);
      Input.ensure c.input 1
    done
  in
  match
    Eio.Flow.shutdown c.flow `Send;
    Timers.within c.shared.timers c.shared.limits.close (fun _ -> drop_everything ())
  with
  | Ok () | Error `Timeout -> ()
  | exception (End_of_file | Eio.Io _) -> ()

(* [true] when the first byte of a request is there. Nobody is told when a
   connection without a request ends: that is no failure. *)
let await_request c ~is_first =
  let { timers; limits; _ } = c.shared in
  let first_byte limit =
    (* The first request of a new connection is probably on its way. *)
    let stop_waiting () =
      if is_first then Timers.set limit limits.close else Timers.expire limit
    in
    told_to_stop c.shared stop_waiting (fun () -> Input.ensure c.input 1)
  in
  Input.length c.input > 0
  ||
  match Timers.within timers limits.idle first_byte with
  | Ok () -> true
  | Error `Timeout | (exception End_of_file) -> false

let next_request c =
  c.begun <- false;
  match Timers.within c.shared.timers c.shared.limits.head (fun _ -> Head.read c.input) with
  | Error `Timeout -> refuse c Slow_head
  | Ok (Error e) -> refuse c (Bad_head e)
  | Ok (Ok head) -> (
      match Framing.of_head head with
      | Error e -> refuse c ~head (Bad_framing e)
      | Ok framing -> respond c head framing)
  | exception End_of_file -> Close

let rec requests c ~is_first =
  if await_request c ~is_first then
    match next_request c with
    | Next_request -> requests c ~is_first:false
    | Close -> ()
    | Linger -> linger c

let serve shared ~peer ~reset flow =
  Eio.Switch.run ~name:"connection" @@ fun sw ->
  let flow = (flow :> Eio.Flow.two_way_ty Eio.Resource.t) in
  let c =
    {
      shared;
      peer;
      sw;
      flow;
      input = Input.create ~max_size:shared.limits.head_size flow;
      output =
        Output.create ~timers:shared.timers ~slices:shared.slices ~limit:shared.limits.write flow;
      begun = false;
      end_looks_whole = false;
    }
  in
  (* Also when the server is cancelled while the body is on its way. *)
  Fun.protect
    ~finally:(fun () -> if c.end_looks_whole then reset ())
    (fun () -> requests c ~is_first:true)
