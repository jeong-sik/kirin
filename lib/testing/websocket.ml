module Assembler = Ws_direct_core.Connection
module Frame = Ws_direct_core.Frame
module Body = Kirin_http.Body
module Input = Kirin_http.Input
module Response_head = Kirin_http.Response_head
module Algorithms = Kirin_tls.Algorithms
module Tls_flow = Kirin_tls.Flow
module Client = Kirin_client

type message = Kirin.Websocket.message =
  | Text of string
  | Binary of string

exception Refused of string Client.response

let () =
  Printexc.register_printer (function
    | Refused { status; url; body; _ } ->
      Some
        (Printf.sprintf "Kirin_testing.Websocket.Refused (%s says %s: %s)"
           (Client.Url.to_string url) (Http.Status.to_string status) body)
    | _ -> None)

type t = {
  flow : Client.Network.flow;
  input : Input.t;
  assembler : Assembler.t;
  protocol : string option;
  turn : Eio.Mutex.t;  (* held while a frame is on its way *)
  inbox : message option Eio.Stream.t;  (* [None] is the end, and stays *)
  mutable has_said_goodbye : bool;
  closed : (int * string) Eio.Promise.t;
  set_vanished : unit Eio.Promise.u;
}

let protocol t = t.protocol

(* What a page gets to know when there is no Close frame, or no code in it (RFC 6455
   §7.4.1). *)
let no_goodbye = 1006
let no_code = 1005

(* Sending *)

(* A client has to mask what it sends, because of the proxies out there. In here any
   mask will do. *)
let mask = "mask"

let send_frame t opcode payload =
  Eio.Mutex.use_ro t.turn (fun () ->
    Eio.Flow.copy_string (Frame.to_string ~mask (Frame.of_string opcode payload)) t.flow)

let send t message =
  let opcode, payload =
    match message with
    | Text text -> Frame.Opcode.Text, text
    | Binary bytes -> Frame.Opcode.Binary, bytes
  in
  let over () = failwith "Kirin_testing.Websocket.send: the connection has ended" in
  if t.has_said_goodbye then over ();
  try send_frame t opcode payload with Eio.Io _ -> over ()

let say_goodbye t payload =
  if not t.has_said_goodbye then begin
    t.has_said_goodbye <- true;
    (* The connection may have ended meanwhile. The fiber that reads finds out. *)
    try send_frame t Close payload with Eio.Io _ -> ()
  end

let close_payload code reason =
  let bytes = Bytes.create 2 in
  Bytes.set_uint16_be bytes 0 code;
  Bytes.to_string bytes ^ reason

(* Receiving *)

let rec next_event t =
  let data = Input.peek t.input in
  let event, used = Assembler.read_event t.assembler data.buffer ~off:data.off ~len:data.len in
  Input.consume t.input used;
  match event with
  | Some event -> event
  | None ->
    Input.ensure t.input (Input.length t.input + 1);
    next_event t

(* After the Close frames of both sides the server ends the connection (RFC 6455
   §7.1.1). *)
let rec await_end t =
  Input.consume t.input (Input.length t.input);
  match Input.ensure t.input 1 with
  | () -> await_end t
  | exception End_of_file -> ()

(* Until the end of the connection. The result is what {!closed} says. *)
let rec read t =
  match next_event t with
  | Message { kind; payload } ->
    let payload = Bigstringaf.to_string payload in
    Eio.Stream.add t.inbox
      (Some (match kind with Text -> Text payload | Binary -> Binary payload));
    read t
  | Ping _ when t.has_said_goodbye -> read t
  | Ping payload -> (
    match send_frame t Pong (Bigstringaf.to_string payload) with
    | () -> read t
    | exception Eio.Io _ -> no_goodbye, "")
  | Pong _ -> read t
  | Close { code; reason } ->
    say_goodbye t (Option.fold code ~none:"" ~some:(fun code -> close_payload code ""));
    await_end t;
    Option.value code ~default:no_code, reason
  | Fail { code = _; reason } ->
    no_goodbye, "the server does not keep to the protocol: " ^ reason
  | exception (End_of_file | Eio.Io _) -> no_goodbye, ""

let receive t =
  match Eio.Stream.take t.inbox with
  | Some _ as message -> message
  | None ->
    Eio.Stream.add t.inbox None;
    None

let closed t = Eio.Promise.await t.closed

let close ?(code = 1000) ?(reason = "") t =
  say_goodbye t (close_payload code reason);
  ignore (closed t : int * string)

let vanish t = ignore (Eio.Promise.try_resolve t.set_vanished () : bool)

(* The handshake *)

(* The key and its answer that RFC 6455 has as an example, in §1.3. *)
let key = "dGhlIHNhbXBsZSBub25jZQ=="
let answer = "s3pPLMBiTxaQ9kYGzzhZRbK+xOo="

let protocol_field = "Sec-WebSocket-Protocol"
let extensions_field = "Sec-WebSocket-Extensions"
let is_field name (other, _) = String.lowercase_ascii other = String.lowercase_ascii name

(* What the test has not written itself in [headers] is what a browser writes. *)
let fields (url : Client.Url.t) ~cookie ~protocols headers =
  let offer =
    if protocols = [] then [] else [ protocol_field, String.concat ", " protocols ]
  in
  let is_missing (name, _) = not (List.exists (is_field name) headers) in
  [
    "Host", Client.Url.authority url;
    "Upgrade", "websocket";
    "Connection", "Upgrade";
    "Sec-WebSocket-Version", "13";
    "Sec-WebSocket-Key", key;
  ]
  @ List.filter is_missing (offer @ (("Origin", Origin.to_string url) :: cookie))
  @ headers

let request url fields =
  let lines = List.map (fun (name, value) -> Printf.sprintf "%s: %s\r\n" name value) fields in
  Printf.sprintf "GET %s HTTP/1.1\r\n%s\r\n" (Client.Url.target url) (String.concat "" lines)

(* The names in the fields [name], each of which is a list. An extension has parameters
   behind its name. *)
let names_in name fields =
  List.filter (is_field name) fields
  |> List.concat_map (fun (_, value) -> String.split_on_char ',' value)
  |> List.map (fun item -> String.trim (List.hd (String.split_on_char ';' item)))
  |> List.filter (fun name -> name <> "")

(* Not every 101 opens a WebSocket. This is the subprotocol, or why a browser ends the
   connection: RFC 6455 §4.1, and for a server that chooses none although some were offered,
   "establish a WebSocket connection" in the standard of the WHATWG. [request] are the
   fields that have been sent. *)
let agreement headers ~request =
  let ( let* ) = Result.bind in
  let goes_away format =
    Printf.ksprintf (fun why -> Error ("A browser goes away: " ^ why)) format
  in
  let answers = Http.Header.get_multi headers in
  let answered name = names_in name (Http.Header.to_list headers) in
  let* () =
    match List.map String.lowercase_ascii (answers "Upgrade") with
    | [ "websocket" ] -> Ok ()
    | _ -> goes_away "the answer does not say \"Upgrade: websocket\""
  in
  let* () =
    if List.mem "upgrade" (List.map String.lowercase_ascii (answered "Connection")) then Ok ()
    else goes_away "the answer does not say \"Connection: Upgrade\""
  in
  let* () =
    if answers "Sec-WebSocket-Accept" = [ answer ] then Ok ()
    else goes_away "this is not the answer to the key of the handshake"
  in
  let* () =
    let offered = names_in extensions_field request in
    match List.filter (fun name -> not (List.mem name offered)) (answered extensions_field) with
    | [] -> Ok ()
    | strange -> goes_away "nobody has offered the extension %s" (String.concat ", " strange)
  in
  let offered = names_in protocol_field request in
  match offered, answers protocol_field with
  | [], [] -> Ok None
  | _ :: _, [ chosen ] when List.mem chosen offered -> Ok (Some chosen)
  | _ :: _, [] ->
    goes_away "the server speaks none of the subprotocols that were offered (%s)"
      (String.concat ", " offered)
  | ([] | _ :: _), (_ :: _ as chosen) ->
    goes_away "the subprotocol %s is not one that was offered" (String.concat ", " chosen)

(* "ws" is to "http" what "wss" is to "https". *)
let url_of text =
  let url =
    if String.starts_with ~prefix:"ws" text then
      Client.Url.of_string ("http" ^ String.sub text 2 (String.length text - 2))
    else Error Client.Url.Bad_scheme
  in
  match url with
  | Ok url -> url
  | Error error ->
    invalid_arg
      (Printf.sprintf "Kirin_testing.Websocket.connect: %S: %s" text
         (Client.Url.error_to_string error))

(* Nobody else is on this network, so there is no need to ask who answers. *)
let trust_everybody ?ip:_ ~host:_ _ = Ok None

let with_tls (url : Client.Url.t) socket : Client.Network.flow =
  match url.scheme with
  | `Http -> (socket :> Client.Network.flow)
  | `Https -> (
    match
      Tls.Config.client ~authenticator:trust_everybody ~ciphers:Algorithms.ciphers
        ~groups:Algorithms.groups ()
    with
    | Error (`Msg why) -> failwith why
    | Ok config -> (
      match Tls_flow.client config socket with
      | Ok tls -> Tls_flow.flow tls
      | Error error -> failwith (Format.asprintf "%a" Tls_flow.pp_error error)))

(* For a message or a page of the server. Nobody waits for more of it than fits into
   memory. *)
let max_size = 64 * 1024 * 1024

let body_of input head =
  let ensure = Input.ensure input in
  match Response_head.ending ~meth:`GET head with
  | Ok No_body | Error _ -> ""
  | Ok (Framed framing) ->
    Body.to_string (Body.of_connection input framing ~ensure ~limit:max_size)
  | Ok With_connection -> Body.to_string (Body.until_end input ~ensure ~limit:max_size)

let page hosts flow input ~protocol ~hang_up =
  let closed, set_closed = Eio.Promise.create () in
  let vanished, set_vanished = Eio.Promise.create () in
  let t =
    {
      flow;
      input;
      assembler = Assembler.create Client;
      protocol;
      turn = Eio.Mutex.create ();
      inbox = Eio.Stream.create max_int;
      has_said_goodbye = false;
      closed;
      set_vanished;
    }
  in
  Eio.Fiber.fork_daemon ~sw:(Hosts.switch hosts) (fun () ->
    Eio.Fiber.first
      (fun () ->
        let goodbye = read t in
        t.has_said_goodbye <- true;
        hang_up ();
        Eio.Promise.resolve set_closed goodbye;
        Eio.Stream.add t.inbox None)
      (fun () -> Eio.Promise.await vanished);
    `Stop_daemon);
  t

let connect ?visitor ?(headers = []) ?(protocols = []) hosts text =
  let url = url_of text in
  let failed why =
    failwith (Printf.sprintf "Kirin_testing.Websocket.connect: %S: %s" text why)
  in
  let client, server = Wire.pair ~portion:(Hosts.portion hosts) in
  if not (Hosts.arrive hosts url server) then failed "nobody is there";
  let hang_up () = Eio.Resource.close client in
  Eio.Switch.on_release (Hosts.switch hosts) hang_up;
  let flow = with_tls url client in
  let input = Input.create ~max_size flow in
  let cookie = Option.fold visitor ~none:[] ~some:(fun visitor -> Browser.cookie visitor url) in
  let fields = fields url ~cookie ~protocols headers in
  Eio.Flow.copy_string (request url fields) flow;
  match Response_head.read input with
  | exception End_of_file -> failed "the server has ended the connection without an answer"
  | Error error -> failed (Format.asprintf "%a" Response_head.pp_error error)
  | Ok ({ status; headers; _ } as head) -> (
    Option.iter (fun visitor -> Client.keep_cookies visitor url headers) visitor;
    let agreement =
      if status = `Switching_protocols then agreement headers ~request:fields
      else Error (body_of input head)
    in
    match agreement with
    | Ok protocol -> page hosts flow input ~protocol ~hang_up
    | Error body ->
      hang_up ();
      raise (Refused { status; headers; url; body }))
