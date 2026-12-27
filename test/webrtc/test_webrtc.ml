(** WebRTC tests (Phase 11) -- v1.0.0 real ocaml-webrtc API *)

open Alcotest
open Test_helpers

module WR = Kirin_webrtc

(* Test connection state types *)
let test_webrtc_ice_states () =
  let states : Kirin_webrtc.connection_state list = [
    New; Connecting; Connected; Disconnected; Failed; Closed
  ] in
  check int "connection states count" 6 (List.length states)

(* Test peer creation *)
let test_webrtc_peer_create () =
  let peer = WR.create_peer ~role:WR.Peer.Client () in
  check bool "state is new"
    true (WR.Peer.get_state peer = WR.Peer.New)

(* Test peer creation with custom ICE servers *)
let test_webrtc_peer_ice_servers () =
  let ice_servers = [
    { WR.urls = ["stun:stun.example.com:3478"]; username = None; credential = None };
    { WR.urls = ["turn:turn.example.com:3478"]; username = Some "user"; credential = Some "pass" };
  ] in
  let peer = WR.create_peer ~ice_servers ~role:WR.Peer.Client () in
  check bool "state is new"
    true (WR.Peer.get_state peer = WR.Peer.New)

(* Test DataChannel creation on a peer *)
let test_webrtc_datachannel_create () =
  let peer = WR.create_peer ~role:WR.Peer.Client () in
  let dc = WR.create_datachannel peer ~label:"test-channel" in
  check string "label" "test-channel" dc.WR.Peer.label

(* Test create_offer *)
let test_webrtc_create_offer () =
  let peer = WR.create_peer ~role:WR.Peer.Client () in
  let _ = WR.create_datachannel peer ~label:"data" in
  let offer = WR.create_offer peer in
  check bool "offer type" true (offer.sdp_type = WR.Offer);
  check bool "offer has SDP" true (String.length offer.sdp > 0);
  check bool "SDP contains v=0" true (String.sub offer.sdp 0 3 = "v=0")

(* Test ICE server conversion roundtrip *)
let test_webrtc_ice_server_conversion () =
  let stun : WR.stun_server = {
    urls = ["stun:example.com:3478"];
    username = Some "user";
    credential = Some "pass";
  } in
  let ice = WR.ice_server_of_stun stun in
  let back = WR.stun_of_ice_server ice in
  check (list string) "urls" stun.urls back.urls;
  check (option string) "username" stun.username back.username;
  check (option string) "credential" stun.credential back.credential

let tests = [
  test_case "ice states" `Quick (with_eio test_webrtc_ice_states);
  test_case "peer create" `Quick (with_eio test_webrtc_peer_create);
  test_case "peer ice servers" `Quick (with_eio test_webrtc_peer_ice_servers);
  test_case "datachannel create" `Quick (with_eio test_webrtc_datachannel_create);
  test_case "create offer" `Quick (with_eio test_webrtc_create_offer);
  test_case "ice server conversion" `Quick (with_eio test_webrtc_ice_server_conversion);
]

let () = run "Kirin_webrtc" [ ("WebRTC", tests) ]
