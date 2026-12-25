module Assembler = Ws_direct_core.Connection
module Close_code = Ws_direct_core.Close_code
module Frame = Ws_direct_core.Frame
module Field = Kirin_http.Field
module Input = Kirin_http.Input
module Output = Kirin_http.Output
module Timers = Kirin_http.Timers

type message = Text of string | Binary of string

exception Closed

(* It only goes forward, and can leave out any of these. *)
type phase =
  | Open
  | Last_messages
    (* The client has ended the connection. The application does not know that
       yet, and can answer the messages that came before. *)
  | Read_to_the_end  (* it knows now, and the client has no Close frame yet *)
  | Closing  (* the server has sent a Close frame, and the client has not yet *)
  | Ended  (* nothing can be sent, and nothing will arrive *)

type ping = Not_due | Due | Sent of float  (* when *)

type t = {
  connection : Response.upgraded;
  request_line : string;  (* for the log *)
  protocol : string option;
  max_message : int;
  ping_every : float;
  assembler : Assembler.t;
  (* Messages that wait for [receive], and how much memory they take. *)
  inbox : message Queue.t;
  mutable inbox_size : int;
  mutable phase : phase;
  mutable pong : string option;  (* the answer to the last ping, not sent yet *)
  mutable ping : ping;
  mutable next_ping : Timers.limit option;
  (* When the server began to wait for the bytes that it still waits for.
     [infinity] when it does not read. *)
  mutable listening_since : float;
  (* For the function of the application. It starts at the end. *)
  mutable time_left : Timers.limit option;
  changed : Eio.Condition.t;  (* any of the fields above *)
}

let protocol t = t.protocol
let notify t = Eio.Condition.broadcast t.changed

(* The fibers of a connection run in one domain, so nothing changes between the
   look at the state and the wait. *)
let await_change t = Eio.Condition.await_no_mutex t.changed

let start_time_left t =
  Option.iter (fun limit -> Timers.set limit t.connection.limits.handler) t.time_left

let enter t phase =
  if t.phase = Open then start_time_left t;
  t.phase <- phase;
  notify t

(* -- Sending ---------------------------------------------------------------- *)

let send_frame t opcode payload =
  let { Response.output; _ } = t.connection in
  let header = Frame.header opcode ~length:(String.length payload) in
  match Output.send output [ header; payload ] with
  | () -> ()
  | exception Output.Failed _ ->
    enter t Ended;
    raise Closed
  | exception exn ->
    let backtrace = Printexc.get_raw_backtrace () in
    (match Output.failure output with
     | None -> ()  (* it was cancelled before it began *)
     | Some (Interrupted | Stalled | Lost _) ->
       if t.phase = Open then
         Logger.warn "WebSocket closed: %s: a message was cut short" t.request_line;
       enter t Ended);
    Printexc.raise_with_backtrace exn backtrace

let send t message =
  let opcode, payload =
    match message with
    | Binary s -> Frame.Opcode.Binary, s
    | Text s when String.is_valid_utf_8 s -> Frame.Opcode.Text, s
    | Text _ -> invalid_arg "Websocket.send: the text is not UTF-8"
  in
  match t.phase with
  | Open | Last_messages -> send_frame t opcode payload
  | Read_to_the_end | Closing | Ended -> raise Closed

(* What a Close frame says. *)
let close_payload code reason =
  let code_bytes = Bytes.create 2 in
  Bytes.set_uint16_be code_bytes 0 (Close_code.to_int code);
  Bytes.to_string code_bytes ^ reason

(* No data may follow the Close frame, so the phase changes before it is sent. *)
let send_close t payload =
  enter t Closing;
  try send_frame t Close payload with Closed -> ()

(* Ends the connection from this side. When the client has ended it before, it
   gets the answer that [answer_the_end] has for it. *)
let start_closing t payload =
  match t.phase with
  | Open -> send_close t payload
  | Last_messages -> enter t Read_to_the_end
  | Read_to_the_end | Closing | Ended -> ()

let code_of_int code =
  match Close_code.of_wire code with
  | Ok code -> code
  | Error why -> invalid_arg ("Websocket.close: " ^ why)

let going_away = code_of_int 1001
let internal_error = code_of_int 1011

(* A control frame has 125 bytes, and the code takes two of them. *)
let max_reason_length = 123

let fitting reason =
  let rec length at =
    if at = String.length reason then at
    else
      let char = String.get_utf_8_uchar reason at in
      let next = at + Uchar.utf_decode_length char in
      if Uchar.utf_decode_is_valid char && next <= max_reason_length then length next else at
  in
  String.sub reason 0 (length 0)

let close ?code ?(reason = "") t =
  let code = Option.fold code ~none:Close_code.normal ~some:code_of_int in
  start_closing t (close_payload code (fitting reason))

(* -- Receiving -------------------------------------------------------------- *)

(* About what a message takes besides its bytes. Without it, a client could fill
   the memory with empty ones. *)
let message_overhead = 64

let size = function Text s | Binary s -> String.length s + message_overhead

let rec receive t =
  match Queue.take_opt t.inbox, t.phase with
  | Some message, _ ->
    t.inbox_size <- t.inbox_size - size message;
    notify t;
    Some message
  | None, Open ->
    await_change t;
    receive t
  | None, Last_messages ->
    enter t Read_to_the_end;
    None
  | None, (Read_to_the_end | Closing | Ended) -> None

let rec iter fn t =
  match receive t with
  | None -> ()
  | Some message ->
    fn message;
    iter fn t

(* Waits while the application has enough to do. Then the connection fills up,
   and the client has to wait too. *)
let rec take_in t message =
  match t.phase with
  | Last_messages | Read_to_the_end | Closing | Ended -> ()
  | Open when Queue.is_empty t.inbox || t.inbox_size + size message <= t.max_message ->
    Queue.add message t.inbox;
    t.inbox_size <- t.inbox_size + size message;
    notify t
  | Open ->
    await_change t;
    take_in t message

(* Takes one event at a time out of what has arrived. The rest stays there as
   bytes, which take less memory than messages. *)
let rec next_event t =
  let { Response.input; timers; _ } = t.connection in
  let data = Input.peek input in
  let event, used =
    Assembler.read_event t.assembler data.buffer ~off:data.off ~len:data.len
  in
  Input.consume input used;
  match event with
  | Some event -> event
  | None ->
    t.listening_since <- Timers.now timers;
    Input.ensure input (Input.length input + 1);
    t.listening_since <- infinity;
    next_event t

(* The end comes after the messages: the application learns of it when it asks
   for another one, and only then the client gets its Close frame. It does not
   wait long for an application that is busy, or that never asks. *)
let answer_the_end t payload =
  if t.phase = Open then begin
    enter t Last_messages;
    let { Response.timers; limits; _ } = t.connection in
    match
      Timers.within timers limits.close (fun _ ->
        while t.phase = Last_messages do await_change t done)
    with
    | Ok () | Error `Timeout -> if t.phase <> Ended then send_close t payload
  end;
  enter t Ended

(* Reads to the end, whatever the application does meanwhile. A client can send
   many small frames at once; the other fibers get their turn after each. *)
let rec read t =
  Eio.Fiber.yield ();
  match next_event t with
  | Message { kind; payload } ->
    let payload = Bigstringaf.to_string payload in
    take_in t (match kind with Text -> Text payload | Binary -> Binary payload);
    read t
  | Ping payload ->
    t.pong <- Some (Bigstringaf.to_string payload);
    notify t;
    read t
  | Pong _ -> read t
  | Close { code; reason = _ } ->
    (* The answer repeats the code, if there was one. *)
    answer_the_end t
      (Option.fold code ~none:"" ~some:(fun code -> close_payload (code_of_int code) ""))
  | Fail { code; reason } ->
    Logger.info "WebSocket closed: %s: %s" t.request_line reason;
    answer_the_end t (close_payload code (fitting reason))
  | exception End_of_file -> enter t Ended

(* -- Pings ------------------------------------------------------------------ *)

(* The time for an answer begins when the ping has left, which can take long
   behind a long message. Silence counts only while the server listens: it does
   not hear an answer behind messages that the application leaves waiting. *)
let ping_later t =
  let time_is_up () =
    match t.ping with
    | Sent at when t.listening_since < at ->
      Logger.debug "WebSocket closed: %s: the client does not answer" t.request_line;
      enter t Ended
    | Not_due | Due | Sent _ ->
      t.ping <- Due;
      notify t
  in
  t.next_ping <- Some (Timers.after t.connection.timers t.ping_every time_is_up)

(* Sends what nobody asked for. This is not left to the fiber that reads: while
   it waited for the client to take a pong, it would not read what the client
   may have to get rid of first. Only the last ping needs an answer
   (RFC 6455 §5.5.3). *)
let rec keep_alive t =
  match t.phase, t.pong, t.ping with
  | (Last_messages | Read_to_the_end | Closing | Ended), _, _ -> ()
  | Open, Some payload, _ ->
    t.pong <- None;
    send_frame t Pong payload;
    keep_alive t
  | Open, None, Due ->
    send_frame t Ping "";
    t.ping <- Sent (Timers.now t.connection.timers);
    ping_later t;
    keep_alive t
  | Open, None, (Not_due | Sent _) ->
    await_change t;
    keep_alive t

(* -- Running ---------------------------------------------------------------- *)

(* The application's function, until it returns or its time is over. *)
let call run t =
  let { Response.timers; _ } = t.connection in
  match
    Timers.within timers infinity (fun limit ->
      t.time_left <- Some limit;
      if t.phase <> Open then start_time_left t;
      run t)
  with
  | Ok () -> Ok ()
  | Error `Timeout ->
    Logger.info "WebSocket function cancelled: %s: it went on after the end" t.request_line;
    Ok ()
  (* Also when several of its fibers have seen the end: Eio reports the same
     exception once. *)
  | exception Closed -> Ok ()
  | exception exn ->
    let backtrace = Printexc.get_raw_backtrace () in
    Eio.Fiber.check ();
    Error (exn, backtrace)

let rec await_end t =
  match t.phase with
  | Ended -> ()
  | Open | Last_messages | Read_to_the_end | Closing ->
    await_change t;
    await_end t

let serve run t =
  let { Response.stopping; output; timers; limits; _ } = t.connection in
  Eio.Switch.run ~name:"websocket" @@ fun sw ->
  Eio.Switch.on_release sw (fun () -> Option.iter Timers.cancel t.next_ping);
  let meanwhile fn =
    Eio.Fiber.fork_daemon ~sw (fun () -> (try fn () with Closed -> ()); `Stop_daemon)
  in
  meanwhile (fun () -> read t);
  meanwhile (fun () -> keep_alive t);
  meanwhile (fun () ->
    Eio.Promise.await stopping;
    start_closing t (close_payload going_away ""));
  ping_later t;
  let outcome = call run t in
  let code = match outcome with Ok () -> Close_code.normal | Error _ -> internal_error in
  start_closing t (close_payload code "");
  (* The client answers with a Close frame of its own. *)
  (match Timers.within timers limits.close (fun _ -> await_end t) with
   | Ok () | Error `Timeout -> enter t Ended);
  match outcome, Output.failure output with
  | Error (exn, backtrace), _ -> Printexc.raise_with_backtrace exn backtrace
  (* For the log of the server. *)
  | Ok (), Some ((Stalled | Lost _) as failure) -> raise (Output.Failed failure)
  | Ok (), (Some Interrupted | None) -> ()

(* -- The handshake ---------------------------------------------------------- *)

type origins = [ `Same_host | `Only of string list | `Any ]

type refusal =
  | No_handshake
  | Other_version
  | Bad_key
  | Origin_not_allowed

let version = "13"

(* RFC 6455 §4.1: 16 random bytes in base64. *)
let key_length = 16

let key headers =
  match Http.Header.get_multi headers "sec-websocket-key" with
  | [ key ] -> (
      match Base64.decode key with
      | Ok bytes when String.length bytes = key_length -> Some key
      | Ok _ | Error _ -> None)
  | [] | _ :: _ -> None

(* RFC 6455 §1.3: the proof that the server has understood the handshake. *)
let accept key =
  Digestif.SHA1.digest_string (key ^ "258EAFA5-E914-47DA-95CA-C5AB0DC85B11")
  |> Digestif.SHA1.to_raw_string
  |> Base64.encode_string

let same_text a b = String.equal (String.lowercase_ascii a) (String.lowercase_ascii b)

(* An origin is a scheme, "://", and a host with the port if it is not the
   usual one, which is also how a browser writes the Host field. The scheme can
   differ: behind a proxy that ends TLS, the server speaks plain HTTP. *)
let is_same_host origin headers =
  match Http.Header.get headers "host", String.split_on_char '/' origin with
  | Some host, [ _scheme; ""; authority ] -> same_text host authority
  | _, _ -> false

let check_origin (origins : origins) headers =
  match Http.Header.get headers "origin", origins with
  | None, _ | _, `Any -> Ok ()
  | Some origin, `Same_host when is_same_host origin headers -> Ok ()
  | Some origin, `Only allowed when List.exists (same_text origin) allowed -> Ok ()
  | Some _, (`Same_host | `Only _) -> Error Origin_not_allowed

(* RFC 6455 §4.2.1. The result is the key. *)
let check_handshake origins req =
  let headers = Request.headers req in
  let asks_for name member = List.mem member (Field.members headers name) in
  if not (Request.meth req = `GET && asks_for "upgrade" "websocket" && asks_for "connection" "upgrade")
  then Error No_handshake
  else if Http.Header.get_multi headers "sec-websocket-version" <> [ version ] then
    Error Other_version
  else
    match key headers with
    | None -> Error Bad_key
    | Some key -> Result.map (fun () -> key) (check_origin origins headers)

let request_line req = Http.Method.to_string (Request.meth req) ^ " " ^ Request.path req

let refuse req refusal =
  let status, headers, why =
    match (refusal : refusal) with
    | No_handshake ->
      ( `Upgrade_required,
        [ ("upgrade", "websocket"); ("connection", "upgrade") ],
        "This is a WebSocket: it takes a WebSocket handshake" )
    | Other_version ->
      ( `Upgrade_required,
        [ ("upgrade", "websocket"); ("connection", "upgrade"); ("sec-websocket-version", version) ],
        "Only version 13 of the WebSocket protocol is supported" )
    | Bad_key -> `Bad_request, [], "Sec-WebSocket-Key has to be 16 bytes in base64"
    | Origin_not_allowed -> `Forbidden, [], "Pages from this origin may not connect here"
  in
  Logger.info "WebSocket refused: %s: %s" (request_line req) why
    ~ctx:
      (Http.Header.get (Request.headers req) "origin"
       |> Option.fold ~none:[] ~some:(fun origin -> [ ("origin", `String origin) ]));
  Response.text ~status why |> Response.with_headers headers

let offered req =
  Http.Header.get_multi (Request.headers req) "sec-websocket-protocol"
  |> List.concat_map (String.split_on_char ',')
  |> List.map String.trim

let default_max_message = 1024 * 1024
let default_ping_every = 30.

(* The longest header of a frame from a client: 2 bytes, 8 for the length and 4
   for the mask. *)
let max_header_length = 14

let upgrade ?(origins = `Same_host) ?(protocols = []) ?(max_message = default_max_message)
    ?(ping_every = default_ping_every) req run =
  if max_message <= 0 then invalid_arg "Websocket.upgrade: max_message has to be positive";
  if not (ping_every > 0.) then invalid_arg "Websocket.upgrade: ping_every has to be positive";
  if not (List.for_all Field.is_token protocols) then
    invalid_arg "Websocket.upgrade: a protocol has to be a token";
  match check_handshake origins req with
  | Error refusal -> refuse req refusal
  | Ok key ->
    let offered = offered req in
    let protocol = List.find_opt (fun protocol -> List.mem protocol offered) protocols in
    let headers =
      ("sec-websocket-accept", accept key)
      :: Option.fold protocol ~none:[] ~some:(fun p -> [ ("sec-websocket-protocol", p) ])
    in
    Response.upgrade ~protocol:"websocket" ~headers (fun connection ->
      Input.allow connection.input (max_message + max_header_length);
      serve run
        {
          connection;
          request_line = request_line req;
          protocol;
          max_message;
          ping_every;
          assembler = Assembler.create ~max_message ~max_frame:max_message Server;
          inbox = Queue.create ();
          inbox_size = 0;
          phase = Open;
          pong = None;
          ping = Not_due;
          next_ping = None;
          listening_since = infinity;
          time_left = None;
          changed = Eio.Condition.create ();
        })
