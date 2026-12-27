(* with type user = { name : string } *)
(** Lets the browsers in a room find each other for WebRTC.

    Two browsers can talk directly once each knows how to reach the other. They
    find that out by exchanging a few messages, the offer, the answer and the ICE
    candidates, which somebody has to pass on. That is all that happens here: this
    module knows who is in which room, and never looks into the messages.

    {[
      let relay = Signaling.create ~max_peers:8 ()

      let call req =
        match user_of req with
        | None -> Response.problem `Unauthorized
        | Some user ->
          Signaling.join relay req
            ~room:(Request.param "room" req)
            ~about:(`Assoc [ ("name", `String user.name) ])
            ~ice_servers:(turn_servers_for user)

      let routes = [ Router.get "/calls/:room" call ]
    ]}

    {2 What a browser sees}

    All messages are JSON texts. The first one is
    {@json[
      {"type": "welcome", "id": "…",
       "peers": [{"id": "…", "about": …}],
       "iceServers": […]}
    ]}
    with the own id, everybody who is in the room already, and what
    [new RTCPeerConnection] wants to know. After that:

    - [{"type": "joined", "id": "…", "about": …}]: somebody has come.
    - [{"type": "left", "id": "…"}]: somebody has gone, or has lost the connection.
    - [{"type": "signal", "from": "…", "data": …}]: somebody has sent [data].

    [{"to": "…", "data": …}] sends any JSON value to one in the room. Nobody can send
    in the name of another, or into another room. What is for somebody who has just
    left goes nowhere. All that a browser gets from another one comes behind the
    [joined] and before the [left] of that one.

    So that not both of two browsers begin, the one that comes later calls those in
    its [welcome]. The others wait for the offer. When both may begin, for example
    with another video later, the one that came later can be the polite one of the
    {{:https://www.w3.org/TR/webrtc/#perfect-negotiation-example}perfect negotiation}.

    {2 When a connection ends}

    A page sees the code and the reason in the [close] event of its [WebSocket]:

    - 1013: the room is full.
    - 1008: a message was not as above, and the reason says where. Or 1 MiB of news
      about who has come and gone waits for this client, and it does not read them.
    - 1003 for a binary message, and 1009 for one of more than 64 KiB.

    Nobody has to wait because another one does not read, except somebody who sends
    that one a lot: while 1 MiB of the messages of a client is unread, the server takes
    no more from it.

    {2 Limits of this}

    A room is in the memory of one process, and all of its peers have to come to that
    one. The ids and [about] are shown to everybody in the room, and so are the
    [ice_servers] with their passwords: decide who may come before {!join}.

    @since 3.0.0
    @status stable *)

type t

(** Where a browser can ask for its own address, with an address such as
    ["stun:stun.example.com:3478"], or have its data passed on, with one such as
    ["turn:turn.example.com:3478"]. TURN wants to know a name and a password. This is the
    {{:https://www.w3.org/TR/webrtc/#dom-rtciceserver}[RTCIceServer]} of the browser. *)
type ice_server = {
  urls : string list;
  username : string option;
  credential : string option;
}

(** [create ()] has no rooms yet. A room begins with the first one who comes and ends
    with the last one who goes. It can be used from several domains.

    @param max_peers how many can be in a room at once (default: as many as like).
    When all talk to all, eight have 28 connections, and each of them sends its video
    seven times.
    @raise Invalid_argument if [max_peers] is less than 1. *)
val create : ?max_peers:int -> unit -> t

(** [join t ~room req] is the response that brings the client of [req] into [room], as
    the last step of a handler. It stays there as long as its WebSocket connection.
    What is not a WebSocket handshake is refused as by {!Websocket.upgrade}.

    @param origins the pages that may connect, see {!Websocket.origins} (default:
    those of this host).
    @param about what the others learn about this one, such as a name (default:
    [null]). It comes from the server, so they can believe it. Everybody in the room
    gets it, and everybody who comes later, so it should be short.
    @param ice_servers where the browser can ask for its own address (STUN) or have
    its data passed on (TURN). The default is none, and then only browsers in the
    same network find each other.
    @raise Invalid_argument if {!Json.parse} does not take [about] when it is written
    down, because a text in it is not UTF-8 for example. *)
val join :
  ?origins:Websocket.origins ->
  ?about:Yojson.Safe.t ->
  ?ice_servers:ice_server list ->
  t ->
  room:string ->
  Request.t ->
  Response.t

(** The rooms that are there now, and how many are in each. *)
val rooms : t -> (string * int) list
