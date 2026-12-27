type t = {
  transport : Transport.t;
  application : Application.t;
  room : (unit, Load.full) result;  (* Whether the server can take on the request. *)
  head : Head.t option;
  failure : unit -> Output.failure option;
  (* The status of the response, when a part of it may have left. *)
  mutable status : Http.Status.t option;
  mutable ended : (Application.ending * float) option;  (* how, and when *)
  mutable asks_for_go_ahead : bool;
  (* The limits of the handler: one inside of the other, or next to each other. *)
  mutable handler_times : Timers.limit list;
  mutable waited : float;  (* seconds, for the body *)
}

let run (transport : Transport.t) (application : Application.t) ~head ~start ~sent ~failure fn =
  Load.during_request transport.shared.load @@ fun room ->
  let t =
    {
      transport;
      application;
      room;
      head;
      failure;
      status = None;
      ended = None;
      asks_for_go_ahead = Option.fold head ~none:false ~some:Head.expects_continue;
      handler_times = [];
      waited = 0.;
    }
  in
  let finished () =
    let ending, time =
      match t.ended with
      | Some ended -> ended
      | None ->
        let ending : Application.ending = if Eio.Fiber.is_cancelled () then Stopped else Cut in
        ending, Timers.now transport.shared.timers
    in
    let seconds = time -. start in
    application.on_finished head { status = t.status; sent = sent (); seconds; ending }
  in
  Fun.protect ~finally:finished (fun () -> fn t)

(* What comes first is the end. It is [ending], unless the client has not taken what was
   sent. *)
let ends_as t (ending : Application.ending) =
  if Option.is_none t.ended then begin
    let ending : Application.ending =
      match t.failure () with
      | Some Stalled -> Stalled
      | Some (Lost _) -> Client_left
      (* Something in the application has cancelled a [send]. *)
      | Some Interrupted | None -> ending
    in
    t.ended <- Some (ending, Timers.now t.transport.shared.timers)
  end

(* The client *)

(* Fails the switch of its request. *)
exception Client_left

let client_left sw = Eio.Switch.fail sw Client_left

let for_client t fn =
  match Eio.Switch.run ~name:"request" fn with
  | result -> Some result
  | exception Client_left ->
    ends_as t Client_left;
    None

(* The request *)

let asks_for_go_ahead t = t.asks_for_go_ahead

let await_body t ~arrived ~go_ahead wait =
  (* Behind the head of the response it would be a part of the body. *)
  if t.asks_for_go_ahead && Option.is_none t.status then begin
    t.asks_for_go_ahead <- false;
    try go_ahead () with Output.Failed _ -> raise (Body.Failed Cut_short)
  end;
  let { Transport.timers; limits; _ } = t.transport.shared in
  let wait_in_time () =
    let earned = float_of_int arrived /. float_of_int limits.body_rate in
    let start = Timers.now timers in
    Fun.protect
      ~finally:(fun () -> t.waited <- t.waited +. Timers.now timers -. start)
      (fun () ->
        match Timers.within timers (limits.body +. earned -. t.waited) (fun _ -> wait ()) with
        | Ok () -> ()
        | Error `Timeout -> raise (Body.Failed Timed_out))
  in
  (* Nobody knows here which part of the handler it is that waits. *)
  List.fold_left (fun wait limit () -> Timers.paused limit wait) wait_in_time t.handler_times ()

let failure_of exn backtrace : Application.failure =
  match exn with
  | Body.Failed e -> Bad_body e
  | Application.Too_slow -> Slow_handler
  | exn -> Raised (exn, backtrace)

(* What an exception means. When the client has left or the server stops, [exn]
   follows from that, and this raises [Cancelled] again. [exn] itself does not
   tell: [Cancelled] also comes out of other work that a handler waits for. *)
let own_failure exn =
  let backtrace = Printexc.get_raw_backtrace () in
  Eio.Fiber.check ();
  failure_of exn backtrace

let status_alone status = { Response.status; headers = Http.Header.init (); body = String "" }

(* The time of [limit]. It stands still while the body is waited for, so [t] has to know
   it. *)
let rec time_of t limit : Application.time =
  t.handler_times <- limit :: t.handler_times;
  let inside fn =
    match t.status with
    (* There is no other answer any more. *)
    | Some _ -> Ok (fn Application.no_limit)
    | None ->
      Timers.inside limit (fun inner ->
        Fun.protect
          (fun () -> fn (time_of t inner))
          ~finally:(fun () ->
            t.handler_times <- List.filter (fun other -> other != inner) t.handler_times))
  in
  { set = Timers.set limit; inside }

(* [fn ()] in a fiber of its own, until [sw] ends. An exception that failed the
   switch would end the request, whatever the handler thinks of it. *)
let fork ~sw fn =
  match Eio.Switch.get_error sw with
  (* The request is over: nothing would run, and nobody would say so. *)
  | Some exn -> Eio.Promise.create_resolved (Error exn)
  | None ->
    let result, finish = Eio.Promise.create () in
    Eio.Fiber.fork_daemon ~sw (fun () ->
      Eio.Promise.resolve finish
        (match fn () with value -> Ok value | exception exn -> Error exn);
      `Stop_daemon);
    result

let call t ~sw ~body head target =
  let { Transport.peer; is_secure; shared = { timers; limits; _ }; _ } = t.transport in
  let respond limit =
    t.application.respond
      {
        head;
        target;
        body;
        peer;
        is_secure;
        time = time_of t limit;
        fork = (fun fn -> fork ~sw fn);
        timers = Some timers;
      }
  in
  match t.room with
  | Error why -> Error (Application.Full why)
  | Ok () -> (
      match Timers.within timers limits.handler respond with
      | Ok response -> Ok response
      | Error `Timeout -> Error Application.Slow_handler
      | exception exn -> Error (own_failure exn))

let respond t ~sw ~body (head : Head.t) =
  match head.target with
  | Whole_server -> Ok (status_alone `OK)
  | Resource target -> call t ~sw ~body head target

(* The response *)

let begins t status = t.status <- Some status
let ends t = ends_as t Whole

exception Wrong_length of { declared : int; written : int }

let () =
  Printexc.register_printer (function
    | Wrong_length { declared; written } ->
      Some (Printf.sprintf "the body has %d bytes but declares a length of %d" written declared)
    | _ -> None)

(* A fiber may outlive the writer and still hold [send]: its bytes would land
   inside the next response. *)
let write_body t ~length ~await_turn write send =
  let { Transport.timers; _ } as shared = t.transport.shared in
  let written = ref 0 and ended = ref false in
  let require condition =
    match length with
    | Some declared when not (condition declared) ->
      raise (Wrong_length { declared; written = !written })
    | Some _ | None -> ()
  in
  let send chunk =
    if !ended then Response.too_late_to_send ();
    written := !written + String.length chunk;
    require (fun declared -> !written <= declared);
    send chunk
  in
  let stopping, stop = Eio.Promise.create () in
  Transport.told_to_stop shared (Eio.Promise.resolve stop) (fun () ->
    Fun.protect
      ~finally:(fun () -> ended := true)
      (fun () -> write { Response.send; await_turn; stopping; timers = Some timers }));
  require (fun declared -> !written = declared)

(* Whether [exn] only follows from a client that takes nothing. An upgraded protocol goes
   on without its output, so one that raises something else has failed itself. *)
let is_because_of_client t (body : Response.body) exn =
  match t.failure (), body, exn with
  | Some (Stalled | Lost _), (String _ | Stream _), _ -> true
  | Some (Stalled | Lost _), Upgrade _, Output.Failed _ -> true
  | Some (Stalled | Lost _), Upgrade _, _ -> false
  | (Some Interrupted | None), _, _ -> false

let deliver t ~problem ~send ~cut outcome =
  let { Application.on_failure; amend; report; _ } = t.application in
  (* [Error failure] when nothing was sent. *)
  let attempt response =
    let response = amend response in
    match problem response with
    | Some why -> Error (Application.Bad_response why)
    | None -> (
        match send response with
        | next ->
          ends t;
          Ok next
        | exception exn ->
          let failure = own_failure exn in
          if Option.is_none t.status && Option.is_none (t.failure ()) then Error failure
          else begin
            ends_as t Cut;
            if not (is_because_of_client t response.body exn) then
              report t.head
                (match response.body with
                 | Upgrade _ -> Upgraded_failed failure
                 | String _ | Stream _ -> Writer_failed failure);
            Ok (cut response.body)
          end)
  in
  let send_status_alone failure trouble =
    report t.head (No_failure_response trouble);
    let response = status_alone (Application.failure_status failure) in
    match attempt response with
    | Ok next -> next
    | Error _ -> cut response.body
  in
  let send_failure failure =
    match on_failure t.head failure with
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
