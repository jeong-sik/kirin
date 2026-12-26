module Input = Kirin_http.Input
module Slices = Kirin_http.Slices

(* Keys need random numbers. This generator asks the operating system each time,
   so several domains may use it. An application that has chosen another one
   keeps it. *)
let () =
  match Mirage_crypto_rng.default_generator () with
  | (_ : Mirage_crypto_rng.g) -> ()
  | exception Mirage_crypto_rng.No_default_generator -> Mirage_crypto_rng_unix.use_default ()

type error =
  | Not_tls
  | Ended
  | Failed of Tls.Engine.failure

let pp_error ppf = function
  | Not_tls -> Format.pp_print_string ppf "the other side does not speak TLS"
  | Ended -> Format.pp_print_string ppf "the connection ended before the TLS handshake was over"
  | Failed failure -> Format.fprintf ppf "TLS: %a" Tls.Engine.pp_failure failure

type Eio.Exn.err += E of Tls.Engine.failure

(* A write after the goodbye. A socket has the same error for it. *)
type Eio.Exn.Backend.t += Said_goodbye

let () =
  Eio.Exn.register_pp (fun ppf -> function
    | E failure -> Format.fprintf ppf "TLS (%a)" Tls.Engine.pp_failure failure; true
    | _ -> false);
  Eio.Exn.Backend.register_pp (fun ppf -> function
    | Said_goodbye -> Format.pp_print_string ppf "Said_goodbye"; true
    | _ -> false)

type state =
  | Open
  | Ended_by of [ `Goodbye | `Cut ]  (* by the other side; ours is still open *)
  | Broken of Tls.Engine.failure

type connection = {
  transport : Eio.Flow.two_way_ty Eio.Resource.t;
  incoming : Input.t;
  mutable engine : Tls.Engine.state;
  mutable state : state;
  mutable said_goodbye : bool;
  (* What the engine has encrypted and nobody has sent yet. Each record has a
     number that its key depends on, so they have to leave in this order. For
     that nothing may wait between a call of the engine and [Queue.push]. *)
  unsent : string Queue.t;
  mutable sent : int;  (* bytes of the first one in [unsent] *)
  sending : Eio.Mutex.t;
  (* The text of the last record that was opened, empty when it has been read. *)
  mutable text : string;
  mutable read : int;  (* bytes of [text] *)
  mutable without_text : int;  (* records since the last one with a text *)
}

type t = {
  connection : connection;
  session : Tls.Core.epoch_data;
}

(* A record: its header, which ends with the length of the rest, and the rest.
   No version allows a longer one than this (RFC 5246 §6.2.3). *)
let header_size = 5
let length_at = 3
let max_length = 16384 + 2048

let connection transport engine =
  let transport = (transport :> Eio.Flow.two_way_ty Eio.Resource.t) in
  {
    transport;
    incoming = Input.create ~max_size:(4 * (header_size + max_length)) transport;
    engine;
    state = Open;
    said_goodbye = false;
    unsent = Queue.create ();
    sent = 0;
    sending = Eio.Mutex.create ();
    text = "";
    read = 0;
    without_text = 0;
  }

(* Writing *)

(* So much is encrypted at a time. *)
let records_at_once = 4
let max_write = records_at_once * 16384

(* One of these holds what comes out of that. TLS adds less than 64 bytes to a
   record. *)
let slice_size = max_write + (records_at_once * 64)
let slices = Domain.DLS.new_key (fun () -> Slices.create ~size:slice_size)

(* Sends all that there is. Whoever comes meanwhile waits, and may find that its
   own part has left with the rest. *)
let send_all c =
  let rec send slice =
    match Queue.peek_opt c.unsent with
    | None -> ()
    | Some records ->
      let left = String.length records - c.sent in
      let size = min left (Cstruct.length slice) in
      Cstruct.blit_from_string records c.sent slice 0 size;
      let n = Eio.Flow.single_write c.transport [ Cstruct.sub slice 0 size ] in
      if n < left then c.sent <- c.sent + n
      else begin
        ignore (Queue.pop c.unsent : string);
        c.sent <- 0
      end;
      send slice
  in
  if not (Queue.is_empty c.unsent) then
    Eio.Mutex.use_ro c.sending (fun () -> Slices.lend (Domain.DLS.get slices) send)

(* The first bytes of [buffers], at most [size] of them. *)
let first size buffers =
  let text = Bytes.create (min size (Cstruct.lenv buffers)) in
  let rec fill from = function
    | buffer :: rest when from < Bytes.length text ->
      let n = min (Cstruct.length buffer) (Bytes.length text - from) in
      Cstruct.blit_to_bytes buffer 0 text from n;
      fill (from + n) rest
    | _ :: _ | [] -> ()
  in
  fill 0 buffers;
  Bytes.unsafe_to_string text

let broken failure = Eio.Exn.create (E failure)

let single_write c buffers =
  (* Before anything new is encrypted, so that no more than one write waits in
     [unsent], and so that this one has done nothing when it is cancelled here. *)
  send_all c;
  (match c.state with
   | Broken failure -> raise (broken failure)
   | Open | Ended_by _ -> ());
  let text = first max_write buffers in
  if text <> "" then begin
    match Tls.Engine.send_application_data c.engine [ text ] with
    | None -> raise (Eio.Net.err (Connection_reset Said_goodbye))
    | Some (engine, records) -> (
      c.engine <- engine;
      Queue.push records c.unsent;
      try send_all c with Eio.Cancel.Cancelled _ -> ())
  end;
  String.length text

(* Reading *)

(* Waits for a record, and returns its size. *)
let await_record c =
  Input.ensure c.incoming header_size;
  let length = Cstruct.BE.get_uint16 (Input.peek c.incoming) length_at in
  (* The header is enough for the engine to refuse one that is too long. *)
  let size = header_size + if length > max_length then 0 else length in
  Input.ensure c.incoming size;
  size

(* Hands the next record to the engine. Nothing waits in here. *)
let open_record c size =
  let record = Cstruct.to_string ~len:size (Input.peek c.incoming) in
  Input.consume c.incoming size;
  match Tls.Engine.handle_tls c.engine record with
  | Error (failure, `Response alert) ->
    Queue.push alert c.unsent;
    c.state <- Broken failure
  | Ok (engine, ended, `Response answer, `Data text) ->
    c.engine <- engine;
    Option.iter (fun answer -> Queue.push answer c.unsent) answer;
    if Option.is_some ended then c.state <- Ended_by `Goodbye;
    Option.iter (fun text -> c.text <- text) text

(* The engine wants to tell the other side why it gives up. The failure is what
   counts, also when that side has left already. *)
let send_alert c = try send_all c with Eio.Io _ -> ()

(* An answer to the other side, such as a new key, leaves with the next write. To
   send it from here could wait for ever: for a side that does not read because
   it waits until we have read. RFC 8446 §4.6.3 wants it before our next text and
   not earlier. When there are more than this, the other side has to take them
   first. *)
let max_answers = 16

let unexpected why : Tls.Engine.failure = `Fatal (`Unexpected (`Message why))

(* Records without a text are allowed: one can hide with them how much is being
   said, or ask for new keys. But each costs us more than the other side. *)
let max_without_text = 32

(* The last text has been read completely, so [c.text] is empty. *)
let read_record c =
  if Queue.length c.unsent > max_answers then send_all c;
  match await_record c with
  | exception End_of_file -> c.state <- Ended_by `Cut
  | size -> (
    open_record c size;
    c.without_text <- (if c.text = "" then c.without_text + 1 else 0);
    match c.state with
    | Broken _ -> send_alert c
    | Ended_by _ -> ()
    | Open ->
      if c.without_text > max_without_text then
        c.state <- Broken (unexpected "too many records without a text"))

let rec single_read c buffer =
  let left = String.length c.text - c.read in
  if left > 0 then begin
    let n = min left (Cstruct.length buffer) in
    Cstruct.blit_from_string c.text c.read buffer 0 n;
    c.read <- c.read + n;
    (* A connection that waits for its next text does not need the last one. *)
    if n = left then begin
      c.text <- "";
      c.read <- 0
    end;
    n
  end
  else
    match c.state with
    | Broken failure -> raise (broken failure)
    | Ended_by _ -> raise End_of_file
    | Open ->
      read_record c;
      single_read c buffer

(* The end *)

let shutdown c how =
  (match how with
   | `Receive -> ()
   | `Send | `All -> (
     match c.state with
     | Broken _ -> ()
     | Open | Ended_by _ ->
       if not c.said_goodbye then begin
         c.said_goodbye <- true;
         let engine, goodbye = Tls.Engine.send_close_notify c.engine in
         c.engine <- engine;
         Queue.push goodbye c.unsent
       end;
       send_all c));
  Eio.Flow.shutdown c.transport how

(* The handshake *)

(* Records of a kind that TLS has begin with one of a few numbers. No text does. *)
let speaks_tls c =
  Input.ensure c.incoming 1;
  Option.is_some
    (Tls.Packet.int_to_content_type (Cstruct.get_uint8 (Input.peek c.incoming) 0))

(* The engine keeps a message until all of it is there, and copies it for each
   record that adds to it. The largest thing in a handshake is a list of
   certificates, and that has some kilobytes. *)
let max_handshake = 256 * 1024

let rec agree c =
  if Input.received c.incoming > max_handshake then
    c.state <- Broken (unexpected "a handshake that is too long");
  match c.state with
  | Broken failure ->
    send_alert c;
    Error (Failed failure)
  | Ended_by _ -> Error Ended
  | Open -> (
    send_all c;
    match Tls.Engine.epoch c.engine with
    | Ok session when not (Tls.Engine.handshake_in_progress c.engine) ->
      Ok { connection = c; session }
    | Ok _ | Error () ->
      let size = await_record c in
      open_record c size;
      agree c)

let handshake c =
  match
    send_all c;
    speaks_tls c
  with
  | false -> Error Not_tls
  | true -> ( try agree c with End_of_file -> Error Ended)
  | exception End_of_file -> Error Ended

let client config transport =
  let engine, hello = Tls.Engine.client config in
  let c = connection transport engine in
  Queue.push hello c.unsent;
  handshake c

let server config transport = handshake (connection transport (Tls.Engine.server config))

module Text = struct
  type t = connection

  let read_methods = []
  let single_read = single_read
  let single_write = single_write
  let copy c ~src = Eio.Flow.Pi.simple_copy ~single_write c ~src
  let shutdown = shutdown
end

let flow =
  let ops = Eio.Flow.Pi.two_way (module Text) in
  fun t -> Eio.Resource.T (t.connection, ops)

let protocol t = t.session.alpn_protocol
let session t = t.session

let ending t =
  match t.connection.state with
  | Ended_by how -> Some how
  | Open | Broken _ -> None
