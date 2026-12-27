(** A program that is one end of a WebRTC connection.

    Browsers find each other with {!Kirin.Signaling}, and a page with calls or shared
    documents needs nothing else from its server.

    This is for a program that is one of the two ends itself. It wraps ocaml-webrtc: the
    modules of the protocols ({!Sdp}, {!Ice}, {!Dcep}) and {!Peer}, which puts them
    together. {!Peer} is for experiments between two programs of your own, see there.

    @since 1.0.0
    @status experimental
    This module's API may change in future versions. *)

(** {1 Connection State}

    The one of {!Peer.get_state}. For the states of ICE there is
    [Webrtc.Ice.connection_state]. *)

type connection_state = Webrtc.Webrtc_eio.connection_state =
  | New
  | Connecting
  | Connected
  | Disconnected
  | Failed
  | Closed

(** {1 Signaling Types} *)

(** ICE candidate for signaling (lightweight, string-based). *)
type ice_candidate = {
  candidate : string;
  sdp_mid : string option;
  sdp_mline_index : int option;
  ufrag : string option;
}

(** SDP type per RFC 3264. *)
type sdp_type = Offer | Answer | Pranswer | Rollback

(** Session description containing SDP type and body. *)
type session_description = {
  sdp_type : sdp_type;
  sdp : string;
}

(** {1 ICE Server Configuration} *)

(** The one that {!Kirin.Signaling.join} tells the browsers. *)
type stun_server = Kirin.Signaling.ice_server = {
  urls : string list;
  username : string option;
  credential : string option;
}

(** List of ICE servers (STUN/TURN). *)
type ice_servers = stun_server list

(** Default ICE servers (Google public STUN). *)
val default_ice_servers : ice_servers

(** {1 Type Conversions}

    Between the types above and those of ocaml-webrtc. *)

(** Parse a signaling candidate string into a structured SDP candidate. *)
val sdp_candidate_of_signaling :
  ice_candidate -> (Webrtc.Sdp.ice_candidate, string) result

(** Convert a structured SDP candidate to a signaling candidate. *)
val signaling_of_sdp_candidate :
  ?sdp_mid:string ->
  ?sdp_mline_index:int ->
  ?ufrag:string ->
  Webrtc.Sdp.ice_candidate -> ice_candidate

(** Convert a Kirin STUN server to an ocaml-webrtc ICE server. *)
val ice_server_of_stun : stun_server -> Webrtc.Ice.ice_server

(** Convert an ocaml-webrtc ICE server to a Kirin STUN server. *)
val stun_of_ice_server : Webrtc.Ice.ice_server -> stun_server

(** {1 Protocol Module Re-exports}

    Direct access to ocaml-webrtc protocol stack modules. *)

module Sdp = Webrtc.Sdp
module Ice = Webrtc.Ice
module Stun = Webrtc.Stun
module Turn = Webrtc.Turn
module Dcep = Webrtc.Dcep

(** {1 An end of a connection}

    ICE, DTLS, SCTP and data channels on Eio, see {!Webrtc.Webrtc_eio}.

    It does not know whom it talks to: it has no certificate of its own, and does not
    compare that of the other end with the fingerprint in the session description. So
    whoever is on the way between the two can read and change everything, and a
    browser, which does compare, refuses the connection. *)

module Peer = Webrtc.Webrtc_eio

(** {1 Kirin-Style Helpers} *)

(** [create_peer ?ice_servers ~role ()] creates a WebRTC peer.
    Converts Kirin {!stun_server} list to protocol ICE configuration. *)
val create_peer : ?ice_servers:ice_servers -> role:Peer.role -> unit -> Peer.t

(** [create_datachannel peer ~label] creates a DataChannel on a peer. *)
val create_datachannel : Peer.t -> label:string -> Peer.datachannel

(** [send_datachannel peer channel data] sends string data on a channel.
    Returns [Ok bytes_sent] or [Error msg]. *)
val send_datachannel : Peer.t -> Peer.datachannel -> string -> (int, string) result

(** [create_offer peer] is an SDP offer with the ICE credentials of [peer]. The
    fingerprint in it is all zeros, because {!Peer} has no certificate. *)
val create_offer : Peer.t -> session_description

(** [create_answer peer ~remote_sdp] is the answer to an offer, with the same
    fingerprint as {!create_offer}, or [Error] if [remote_sdp] cannot be parsed. *)
val create_answer : Peer.t -> remote_sdp:string -> (session_description, string) result
