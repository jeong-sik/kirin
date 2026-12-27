type connection_state = Webrtc.Webrtc_eio.connection_state =
  | New
  | Connecting
  | Connected
  | Disconnected
  | Failed
  | Closed

(** {1 Signaling Types}

    See {!sdp_candidate_of_signaling} to convert to structured ocaml-webrtc
    types. *)

(** ICE candidate for signaling. The [candidate] field contains the SDP
    candidate attribute string (e.g. ["candidate:... typ host ..."]). *)
type ice_candidate = {
  candidate : string;
  sdp_mid : string option;
  sdp_mline_index : int option;
  ufrag : string option;
}

(** SDP type *)
type sdp_type = Offer | Answer | Pranswer | Rollback

(** Session Description *)
type session_description = {
  sdp_type : sdp_type;
  sdp : string;
}

(** {1 ICE Server Configuration} *)

(** STUN/TURN server configuration for signaling.
    See {!ice_server_of_stun} to convert to ocaml-webrtc format. *)
type stun_server = Kirin.Signaling.ice_server = {
  urls : string list;
  username : string option;
  credential : string option;
}

(** ICE server configuration *)
type ice_servers = stun_server list

let default_ice_servers = [
  { urls = ["stun:stun.l.google.com:19302"]; username = None; credential = None };
]

(** {1 Type Conversions}

    Bridge between Kirin signaling types and ocaml-webrtc protocol types. *)

(** Parse a signaling candidate string into a structured SDP candidate.
    The [candidate] field of {!ice_candidate} is parsed via
    {!Webrtc.Sdp.parse_candidate}. *)
let sdp_candidate_of_signaling (c : ice_candidate) =
  Webrtc.Sdp.parse_candidate c.candidate

(** Convert a structured SDP candidate back to a signaling candidate.
    Optionally pass [sdp_mid], [sdp_mline_index], and [ufrag] to preserve
    signaling metadata that is not part of the candidate string. *)
let signaling_of_sdp_candidate ?sdp_mid ?sdp_mline_index ?ufrag
    (c : Webrtc.Sdp.ice_candidate) =
  { candidate = Webrtc.Sdp.candidate_to_string c
  ; sdp_mid
  ; sdp_mline_index
  ; ufrag
  }

(** Convert a Kirin STUN server config to an ocaml-webrtc ICE server config.
    Sets [tls_ca] to [None]. *)
let ice_server_of_stun (s : stun_server) : Webrtc.Ice.ice_server =
  { Webrtc.Ice.urls = s.urls
  ; username = s.username
  ; credential = s.credential
  ; tls_ca = None
  }

(** Convert an ocaml-webrtc ICE server config to a Kirin STUN server config.
    Drops the [tls_ca] field. *)
let stun_of_ice_server (s : Webrtc.Ice.ice_server) : stun_server =
  { urls = s.urls
  ; username = s.username
  ; credential = s.credential
  }

module Sdp = Webrtc.Sdp
module Ice = Webrtc.Ice
module Stun = Webrtc.Stun
module Turn = Webrtc.Turn
module Dcep = Webrtc.Dcep

(** {1 Full WebRTC Stack}

    Re-export of {!Webrtc.Webrtc_eio} — the Eio-based full WebRTC stack
    integrating ICE, DTLS, SCTP, and DataChannels. *)

module Peer = Webrtc.Webrtc_eio

(** {1 Kirin-Style Helpers} *)

(* {!Peer} has no certificate whose fingerprint this could be. *)
let placeholder_dtls_fingerprint =
  { Sdp.hash_func = "sha-256"
  ; Sdp.fingerprint =
      "00:00:00:00:00:00:00:00:00:00:00:00:00:00:00:00:\
       00:00:00:00:00:00:00:00:00:00:00:00:00:00:00:00"
  }

(** Create a WebRTC peer with Kirin ICE server configuration.
    Converts Kirin {!stun_server} list to {!Ice.ice_config}.
    ICE role is derived from the WebRTC [role]:
    [Client] maps to [Ice.Controlling], [Server] to [Ice.Controlled]. *)
let create_peer ?(ice_servers = default_ice_servers) ~role () =
  let ws_ice_servers = List.map ice_server_of_stun ice_servers in
  let ice_role = match role with
    | Peer.Client -> Ice.Controlling
    | Peer.Server -> Ice.Controlled
  in
  let ice_config =
    { Peer.default_ice_config with
      ice_servers = ws_ice_servers
    ; role = ice_role
    }
  in
  Peer.create ~ice_config ~role ()

(** Create a DataChannel on a peer.
    Shorthand for {!Peer.create_datachannel}. *)
let create_datachannel peer ~label =
  Peer.create_datachannel peer ~label

(** Send string data on a DataChannel.
    Converts to bytes internally.
    Returns [Ok bytes_sent] or [Error msg]. *)
let send_datachannel peer channel data =
  Peer.send_channel peer channel (Bytes.of_string data)

let create_offer peer =
  let ufrag, pwd = Peer.get_local_credentials peer in
  let sdp =
    Sdp.create_datachannel_offer
      ~ice_ufrag:ufrag ~ice_pwd:pwd
      ~fingerprint:placeholder_dtls_fingerprint ~sctp_port:5000
  in
  { sdp_type = Offer; sdp = Sdp.to_string sdp }

let create_answer peer ~remote_sdp =
  match Sdp.parse remote_sdp with
  | Error e -> Error (Printf.sprintf "Failed to parse remote SDP: %s" e)
  | Ok offer_session ->
    let ufrag, pwd = Peer.get_local_credentials peer in
    let sdp =
      Sdp.create_answer
        ~offer:offer_session
        ~ice_ufrag:ufrag ~ice_pwd:pwd
        ~fingerprint:placeholder_dtls_fingerprint
    in
    Ok { sdp_type = Answer; sdp = Sdp.to_string sdp }
