module Content = Kirin_http.Body
module Field = Kirin_http.Field
module Head = Kirin_http.Response_head
module Input = Kirin_http.Input
module Output = Kirin_http.Output
module Timers = Kirin_http.Timers

type 'a outcome =
  | Answered of 'a
  | Failed of Error.reason
  | Unanswered

(* {1 The request} *)

let slices = Domain.DLS.new_key Output.slices

(* A server may answer before it has read the whole request, for example that it is too
   long. So a fiber of its own sends it. The result says how that has ended. *)
let start_sending ~sw ~timers ~limit flow message =
  let sent, set_sent = Eio.Promise.create () in
  let output = Output.create ~timers ~slices:(Domain.DLS.get slices) ~limit flow in
  Eio.Fiber.fork_daemon ~sw (fun () ->
    let result =
      match Output.send output (Message.to_strings message) with
      | () -> Ok ()
      | exception Output.Failed failure -> Error failure
    in
    Eio.Promise.resolve set_sent result;
    `Stop_daemon);
  sent

let is_complete sent =
  match Eio.Promise.peek sent with
  | Some (Ok ()) -> true
  | Some (Error (_ : Output.failure)) | None -> false

(* {1 The response} *)

let switching_protocols = 101
let first_final_status = 200

(* The head behind the interim responses, such as 100 and 103. *)
let rec read_final_head input =
  match Head.read input with
  | exception End_of_file -> Failed Error.Connection_lost
  | Error error -> Failed (Bad_response (Head error))
  | Ok head ->
    let status = Http.Status.to_int head.status in
    if status = switching_protocols then Failed (Bad_response Upgrade)
    else if status < first_final_status then read_final_head input
    else Answered head

let read_head input =
  match Input.ensure input 1 with
  | exception End_of_file -> Unanswered
  | () -> read_final_head input

let await_head ~sent input =
  let outcome =
    Eio.Fiber.first
      (fun () -> read_head input)
      (fun () ->
        match Eio.Promise.await sent with
        | Error Output.Stalled -> Failed (Timed_out Silence)
        (* What the server had to say before it closed the connection may still come. *)
        | Ok () | Error (Lost _ | Interrupted) -> Eio.Fiber.await_cancel ())
  in
  (* Since version 1.4 of Eio, [first] returns although the fiber was cancelled while it
     waited for the other one. The program must not get this response then. *)
  Eio.Fiber.check ();
  outcome

(* What follows the head, and a function that ends the read of it that is waiting. There
   is no more than one: the readers of a body take turns. *)
let content ~timers ~silence (connection : Connections.connection) (ending : Head.ending) =
  let input = connection.input in
  let waiting = ref None in
  let ensure n =
    if Input.length input < n then
      match
        Timers.within timers silence (fun limit ->
          waiting := Some limit;
          Input.ensure input n)
      with
      | Ok () -> ()
      | Error `Timeout -> raise (Content.Failed Timed_out)
      | exception End_of_file when connection.was_cut () -> raise (Content.Failed Cut_short)
  in
  let content =
    match ending with
    | No_body -> Content.of_string ""
    | Framed framing -> Content.of_connection input framing ~ensure ~limit:max_int
    | With_connection -> Content.until_end input ~ensure ~limit:max_int
  in
  content, fun () -> Option.iter Timers.expire !waiting

(* {1 The next request on this connection} *)

let max_rest = 64 * 1024

let is_read transport content =
  let discard () = Content.discard content ~at_most:max_rest in
  Content.left content = Some 0
  || Transport.without_waiting transport discard = Some true

(* A request that leaves just before the server closes the connection arrives after
   it. *)
let seconds_on_the_way = 1.

(* How long the connection may be idle. A server can say how long it waits, as in
   "Keep-Alive: timeout=5, max=100". *)
let idle_time headers =
  let timeout member =
    match String.split_on_char '=' member with
    | [ "timeout"; seconds ] -> int_of_string_opt seconds
    | _ -> None
  in
  match List.find_map timeout (Field.members headers "keep-alive") with
  | None -> Connections.longest_idle
  | Some seconds ->
    Float.min (Float.of_int seconds -. seconds_on_the_way) Connections.longest_idle

let fate ~sent (connection : Connections.connection) (head : Head.t) (ending : Head.ending) content
    : Connections.fate =
  let is_free () =
    Head.keeps_connection head && ending <> Head.With_connection
    && is_read (Connections.transport connection.socket) content
    (* More than the response: whose would that be? *)
    && Input.length connection.input = 0
  in
  if not (is_complete sent) then Cut
  else if is_free () then
    let seconds = idle_time head.headers in
    if seconds > 0. then Keep seconds else Close
  else Close

let run (connection : Connections.connection) (message : Message.t) ~timers
    ~(limits : Limits.t) use =
  Eio.Switch.run ~name:"exchange" @@ fun sw ->
  let sent = start_sending ~sw ~timers ~limit:limits.silence connection.flow message in
  match await_head ~sent connection.input with
  | Unanswered -> Unanswered, Connections.Cut
  | Failed reason -> Failed reason, Cut
  | Answered head -> (
    match Head.ending ~meth:message.meth head with
    | Error error -> Failed (Bad_response (Framing error)), Cut
    | Ok ending ->
      let content, end_reading = content ~timers ~silence:limits.silence connection ending in
      let body = Body.of_connection content ~end_reading ~limit:limits.body_size in
      let response =
        { Response.status = head.status; headers = head.headers; url = message.url; body }
      in
      let result =
        Fun.protect (fun () -> use response) ~finally:(fun () -> Body.end_use body)
      in
      Answered result, fate ~sent connection head ending content)
