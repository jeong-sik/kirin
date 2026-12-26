(** WebRTC: connections from browser to browser.

    {!Signaling} lets browsers find each other, and is all that a page with calls or
    shared documents needs from its server.

    The rest is for a program that is one of the two ends itself. It wraps
    ocaml-webrtc: the modules of the protocols ({!Sdp}, {!Ice}, {!Dcep}) and
    {!Peer}, which puts them together. {!Peer} is for experiments between two
    programs of your own, see there.

    @since 1.0.0
    @status experimental
    This module's API may change in future versions. *)

(** {1 Re-exported Types}

    All types from {!Webrtc_config} are included here. *)

include module type of struct include Webrtc_config end

(** {1 Signaling} *)

module Signaling = Webrtc_signaling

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
