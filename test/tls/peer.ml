(* One end of a connection that is the engine of ocaml-tls and nothing else. So a
   test sees what arrives, and can send what {!Kirin_tls.Flow} never sends. *)

type t = {
  connection : Kirin_testing.Connection.t;
  mutable engine : Tls.Engine.state;
  text : Buffer.t;  (* what the other side has said *)
  mutable said_goodbye : bool;
  mutable failure : Tls.Engine.failure option;
}

(* These bytes, as they are. *)
let send_bytes t bytes = Kirin_testing.Connection.send t.connection bytes

(* What has been encrypted, and only then sent: a test may cut it. *)
let encrypt t change =
  let engine, records = change t.engine in
  t.engine <- engine;
  records

let text s engine = Option.get (Tls.Engine.send_application_data engine [ s ])
let goodbye = Tls.Engine.send_close_notify

(* A new key for what we send, and the wish for one for what we read. *)
let new_keys engine =
  match Tls.Engine.key_update ~request:true engine with
  | Ok result -> result
  | Error failure -> failwith (Tls.Engine.string_of_failure failure)

let send t change = send_bytes t (encrypt t change)

exception Refused of Tls.Engine.failure

let take t bytes =
  match Tls.Engine.handle_tls t.engine bytes with
  | Error (failure, `Response alert) ->
    t.failure <- Some failure;
    send_bytes t alert;
    raise (Refused failure)
  | Ok (engine, ended, `Response answer, `Data text) ->
    t.engine <- engine;
    if Option.is_some ended then t.said_goodbye <- true;
    Option.iter (Buffer.add_string t.text) text;
    Option.iter (send_bytes t) answer

(* Takes what has arrived, or waits for something. [false] at the end of the
   connection. *)
let read t =
  let buffer = Cstruct.create 5000 in
  match Eio.Flow.single_read (Kirin_testing.Connection.flow t.connection) buffer with
  | n -> take t (Cstruct.to_string ~len:n buffer); true
  | exception End_of_file -> false

let rec read_to_the_end t = if read t then read_to_the_end t
let received t = Buffer.contents t.text

let rec read_until t condition =
  if not (condition ()) then
    if read t then read_until t condition else failwith "the connection ended too early"

let read_text t length = read_until t (fun () -> Buffer.length t.text >= length)

let begin_with connection engine =
  let t =
    { connection; engine; text = Buffer.create 100; said_goodbye = false; failure = None }
  in
  t, fun () -> read_until t (fun () -> not (Tls.Engine.handshake_in_progress t.engine))

let client config connection =
  let engine, hello = Tls.Engine.client config in
  let t, agree = begin_with connection engine in
  send_bytes t hello;
  agree ();
  t

let server config connection =
  let t, agree = begin_with connection (Tls.Engine.server config) in
  agree ();
  t
