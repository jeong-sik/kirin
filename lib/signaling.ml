module Rooms = Map.Make (String)

(* How many bytes have not been read yet, and who has to do something about it when
   there are too many. *)
module Pile = struct
  type t = { bytes : int Atomic.t; changed : Eio.Condition.t }

  let limit = 1024 * 1024
  let create () = { bytes = Atomic.make 0; changed = Eio.Condition.create () }

  let add t bytes =
    ignore (Atomic.fetch_and_add t.bytes bytes : int);
    Eio.Condition.broadcast t.changed

  let is_high t = Atomic.get t.bytes >= limit

  (* Waits until it [is_high], or is not. *)
  let await t ~is_high:wanted =
    Eio.Condition.loop_no_mutex t.changed (fun () ->
      if Bool.equal (is_high t) wanted then Some () else None)
end

type ice_server = {
  urls : string list;
  username : string option;
  credential : string option;
}

type letter = { text : string; pile : Pile.t  (* it counts there *) }

type peer = {
  id : string;
  about : Yojson.Safe.t;
  inbox : letter Eio.Stream.t;  (* what its client has not read yet *)
  (* Its signals in the inboxes of others. When they are too many, it is this one who
     has to wait: nobody can fill the inbox of another one. *)
  sent : Pile.t;
  (* Who has come and gone, in its own inbox. Nobody can wait with that, so a client
     that does not read has to go. *)
  news : Pile.t;
}

type t = {
  max_peers : int;
  (* Whoever changes a room tells the others in it before it lets go of this, so
     everybody sees the same things in the same order. *)
  lock : Mutex.t;
  mutable rooms : peer list Rooms.t;  (* no list is empty *)
}

(* An offer with audio and video has less than 10 KB. *)
let max_message = 64 * 1024

(* 96 bits: nobody can guess the id of another one. *)
let id_bytes = 12

(* https://www.iana.org/assignments/websocket/#close-code-number *)
let unsupported_data = 1003
let policy_violation = 1008
let try_again_later = 1013

let create ?(max_peers = max_int) () =
  if max_peers < 1 then invalid_arg "Signaling.create: max_peers is less than 1";
  { max_peers; lock = Mutex.create (); rooms = Rooms.empty }

let rooms t =
  Mutex.protect t.lock (fun () -> t.rooms)
  |> Rooms.bindings
  |> List.map (fun (room, peers) -> (room, List.length peers))

(* -- Messages --------------------------------------------------------------- *)

let message kind members = Yojson.Safe.to_string (`Assoc (("type", `String kind) :: members))
let introduce peer = [ ("id", `String peer.id); ("about", peer.about) ]

(* https://www.w3.org/TR/webrtc/#dom-rtciceserver *)
let ice_server { urls; username; credential } =
  let text name = function Some value -> [ (name, `String value) ] | None -> [] in
  `Assoc
    ((("urls", `List (List.map (fun url -> `String url) urls)) :: text "username" username)
     @ text "credential" credential)

let welcome me others ice_servers =
  message "welcome"
    [ ("id", `String me.id);
      ("peers", `List (List.map (fun peer -> `Assoc (introduce peer)) others));
      ("iceServers", `List (List.map ice_server ice_servers)) ]

let signal =
  Schema.(
    obj
      (let+ receiver = field "to" (string ())
       and+ data = field "data" json in
       (receiver, data)))

let read text =
  match Json.parse text with
  | Ok json -> Result.map_error Schema.Error.summary (Schema.decode signal json)
  | Error error -> Error ("the message must be JSON: " ^ Json.error_message error)

(* -- Rooms ------------------------------------------------------------------ *)

let put letter peer =
  Pile.add letter.pile (String.length letter.text);
  Eio.Stream.add peer.inbox letter

let is_read letter = Pile.add letter.pile (-String.length letter.text)
let tell text peer = put { text; pile = peer.news } peer

(* With the lock. *)
let peers t room = Option.value (Rooms.find_opt room t.rooms) ~default:[]

(* Who is there already, or [None] when there is no place left. *)
let enter t room me =
  let news = message "joined" (introduce me) in
  Mutex.protect t.lock (fun () ->
    let others = peers t room in
    if List.compare_length_with others t.max_peers >= 0 then None
    else begin
      t.rooms <- Rooms.add room (me :: others) t.rooms;
      List.iter (tell news) others;
      Some others
    end)

let rec throw_away inbox =
  match Eio.Stream.take_nonblocking inbox with
  | Some letter ->
    is_read letter;
    throw_away inbox
  | None -> ()

let leave t room me =
  let news = message "left" [ ("id", `String me.id) ] in
  Mutex.protect t.lock (fun () ->
    match List.filter (fun peer -> peer != me) (peers t room) with
    | [] -> t.rooms <- Rooms.remove room t.rooms
    | others ->
      t.rooms <- Rooms.add room others t.rooms;
      List.iter (tell news) others);
  (* Nobody finds the inbox any more, and somebody may wait because of it. *)
  throw_away me.inbox

let pass_on t room me receiver data =
  Pile.await me.sent ~is_high:false;
  let text = message "signal" [ ("from", `String me.id); ("data", data) ] in
  Mutex.protect t.lock (fun () ->
    peers t room
    |> List.find_opt (fun peer -> String.equal peer.id receiver)
    |> Option.iter (put { text; pile = me.sent }))

(* -- One connection --------------------------------------------------------- *)

let rec listen t room me ws =
  match Websocket.receive ws with
  | None -> ()
  | Some (Binary _) -> Websocket.close ws ~code:unsupported_data ~reason:"messages are JSON texts"
  | Some (Text text) -> (
      match read text with
      | Ok (receiver, data) ->
        pass_on t room me receiver data;
        listen t room me ws
      | Error why -> Websocket.close ws ~code:policy_violation ~reason:why)

let rec deliver me ws =
  let letter = Eio.Stream.take me.inbox in
  Fun.protect
    ~finally:(fun () -> is_read letter)
    (fun () -> Websocket.send ws (Text letter.text));
  deliver me ws

(* It goes to everybody in the room. What cannot be sent, or not be read, has to come up
   where it was made, and not in the connections of the others. *)
let check_about about =
  let refuse why = invalid_arg ("Signaling.join: about is not JSON: " ^ why) in
  match Json.parse (Yojson.Safe.to_string about) with
  | Ok (_ : Yojson.Safe.t) -> ()
  | Error error -> refuse (Json.error_message error)
  (* Since yojson 3.0 there is no text for NaN and the infinite numbers. *)
  | exception Yojson.Json_error why -> refuse why

let join ?origins ?(about = `Null) ?(ice_servers = []) t ~room req =
  check_about about;
  Websocket.upgrade ?origins ~max_message req (fun ws ->
    let me =
      { id = Secure_random.random_hex id_bytes; about; inbox = Eio.Stream.create max_int;
        sent = Pile.create (); news = Pile.create () }
    in
    match enter t room me with
    | None -> Websocket.close ws ~code:try_again_later ~reason:"the room is full"
    | Some others ->
      Fun.protect ~finally:(fun () -> leave t room me) (fun () ->
        Eio.Fiber.any
          [ (fun () -> listen t room me ws);
            (fun () ->
              Websocket.send ws (Text (welcome me others ice_servers));
              deliver me ws);
            (fun () ->
              Pile.await me.news ~is_high:true;
              Websocket.close ws ~code:policy_violation ~reason:"you do not read what comes") ]))
