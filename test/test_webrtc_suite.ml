(** WebRTC tests (Phase 11) -- v1.0.0 real ocaml-webrtc API *)

open Alcotest
open Test_helpers

module WR = Kirin.WebRTC

(* Test connection state types *)
let test_webrtc_ice_states () =
  let states : Kirin.webrtc_connection_state list = [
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

(* Test Signaling message encoding *)
let test_webrtc_signaling_encode () =
  let msg = WR.Signaling.SdpOffer { from_peer = "peer1"; sdp = "v=0..." } in
  let json = WR.Signaling.encode_message msg in
  check bool "is json object" true (json.[0] = '{');
  let parsed = Yojson.Safe.from_string json in
  let type_field = Yojson.Safe.Util.member "type" parsed |> Yojson.Safe.Util.to_string in
  check string "type is offer" "offer" type_field;
  let sdp_field = Yojson.Safe.Util.member "sdp" parsed |> Yojson.Safe.Util.to_string in
  check string "sdp preserved" "v=0..." sdp_field

(* Test Signaling message decoding *)
let test_webrtc_signaling_decode () =
  let json = {|{"type":"join","peerId":"peer123","room":"test-room"}|} in
  match WR.Signaling.decode_message json with
  | Ok (WR.Signaling.Join { peer_id; room }) ->
    check string "peer_id" "peer123" peer_id;
    check string "room" "test-room" room
  | Ok _ -> fail "expected Join message"
  | Error e -> fail ("decode failed: " ^ e)

(* Test Signaling decode error *)
let test_webrtc_signaling_decode_error () =
  List.iter
    (fun (what, text) ->
      check bool what true (Result.is_error (WR.Signaling.decode_message text)))
    [ ("unknown type", {|{"type":"unknown_type"}|});
      ("no type", "{}");
      ("not JSON", "{");
      ("deeply nested", String.make 1_000_000 '[') ]

(* Test ICE candidate encoding/decoding *)
let test_webrtc_ice_candidate () =
  let candidate : WR.ice_candidate = {
    candidate = "candidate:1 1 UDP 2122252543 192.168.1.1 12345 typ host";
    sdp_mid = Some "0";
    sdp_mline_index = Some 0;
    ufrag = None;
  } in
  let msg = WR.Signaling.IceCandidate { from_peer = "peer1"; candidate } in
  let json = WR.Signaling.encode_message msg in
  let parsed = Yojson.Safe.from_string json in
  let type_field = Yojson.Safe.Util.member "type" parsed |> Yojson.Safe.Util.to_string in
  check string "type is ice-candidate" "ice-candidate" type_field;
  let cand_obj = Yojson.Safe.Util.member "candidate" parsed in
  let cand_str = Yojson.Safe.Util.member "candidate" cand_obj |> Yojson.Safe.Util.to_string in
  check bool "candidate preserved" true (String.length cand_str > 0)

let signaling_upgrade_request () =
  make_test_request
    ~headers:[
      ("upgrade", "websocket");
      ("connection", "Upgrade");
      ("sec-websocket-key", "dGhlIHNhbXBsZSBub25jZQ==");
      ("sec-websocket-version", "13");
    ]
    "/webrtc/signaling?room=r1"

let is_lower_hex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

(* The peer id is the routing key for signaling messages. It must come from
   the OS CSPRNG, so resetting Stdlib.Random to the same seed must not
   reproduce it. *)
let test_webrtc_peer_id_unguessable () =
  let handler = WR.signaling_handler () in
  let peer_id () =
    match Kirin.Response.header "X-Peer-Id" (handler (signaling_upgrade_request ())) with
    | Some id -> id
    | None -> fail "missing X-Peer-Id header"
  in
  Random.init 7;
  let a = peer_id () in
  Random.init 7;
  let b = peer_id () in
  check bool "peer ids differ under the same Random seed" false (String.equal a b);
  let prefix = "peer_" in
  let plen = String.length prefix in
  check string "prefix" prefix (String.sub a 0 plen);
  let suffix = String.sub a plen (String.length a - plen) in
  check int "24 hex chars (96 bits)" 24 (String.length suffix);
  check bool "lowercase hex" true (String.for_all is_lower_hex suffix)

(* Test routes helper *)
let test_webrtc_routes () =
  let routes = WR.routes () in
  check int "route count" 2 (List.length routes)

(* Before this PR, [leave_room] never collected the room itself
   from [server.rooms]; the entry stayed forever even when the
   last peer disconnected.  A stream of unique [room_id]s — easy
   to drive from untrusted Join messages — accumulated entries
   without bound, a slow memory-DoS vector.  Pin the empty-room
   cleanup contract via the new [room_exists] observer. *)

let test_signaling_room_cleanup_on_last_leave () =
  let server = WR.Signaling.create_server () in
  WR.Signaling.join_room server ~room_id:"r1" ~peer_id:"alice";
  check bool "room exists after join" true (WR.Signaling.room_exists server "r1");
  WR.Signaling.leave_room server ~room_id:"r1" ~peer_id:"alice";
  check bool "room collected after last leave"
    false (WR.Signaling.room_exists server "r1")

let test_signaling_room_stays_with_remaining_peer () =
  let server = WR.Signaling.create_server () in
  WR.Signaling.join_room server ~room_id:"r2" ~peer_id:"alice";
  WR.Signaling.join_room server ~room_id:"r2" ~peer_id:"bob";
  WR.Signaling.leave_room server ~room_id:"r2" ~peer_id:"alice";
  check bool "room still alive with remaining peer"
    true (WR.Signaling.room_exists server "r2");
  check (list string) "bob remains in peers" ["bob"]
    (WR.Signaling.get_peers server "r2");
  (* And once Bob leaves, the room is collected too. *)
  WR.Signaling.leave_room server ~room_id:"r2" ~peer_id:"bob";
  check bool "room collected after Bob leaves"
    false (WR.Signaling.room_exists server "r2")

let test_signaling_leave_unknown_room_is_noop () =
  (* A leave for a room that never existed must not crash and must
     not leak a phantom entry. *)
  let server = WR.Signaling.create_server () in
  WR.Signaling.leave_room server ~room_id:"never-existed" ~peer_id:"alice";
  check bool "no phantom room"
    false (WR.Signaling.room_exists server "never-existed")

let test_signaling_rejoin_after_cleanup () =
  (* After the room is collected the id must still be usable —
     [room_exists] tracks current state, not a tombstone. *)
  let server = WR.Signaling.create_server () in
  WR.Signaling.join_room server ~room_id:"r3" ~peer_id:"alice";
  WR.Signaling.leave_room server ~room_id:"r3" ~peer_id:"alice";
  WR.Signaling.join_room server ~room_id:"r3" ~peer_id:"alice";
  check bool "rejoin re-creates the room"
    true (WR.Signaling.room_exists server "r3");
  check (list string) "alice is back in peers" ["alice"]
    (WR.Signaling.get_peers server "r3")

(* A join racing the last leave of the same room must not land in a room
   that leave_room has already dropped from [server.rooms]. Every room
   starts with alice as its only peer. Two domains walk the rooms in
   lockstep: in round i one joins bob to room i while the other removes
   alice from it, both released by a spin barrier. Afterwards bob must be
   listed in every room both workers finished.

   The run stops after [race_max_rounds] rounds or [race_budget_s] seconds,
   whichever comes first, so an overloaded machine runs fewer rounds rather
   than failing. A deadlock fails through [race_timeout_s]. Without the
   join/leave fix, about 0.25-0.5% of rounds lost the join in local runs. *)
let race_max_rounds = 20_000
let race_budget_s = 10.0
let race_timeout_s = 60.0

let test_signaling_join_races_last_leave () =
  Eio_main.run @@ fun env ->
  let domain_mgr = Eio.Stdenv.domain_mgr env in
  let clock = Eio.Stdenv.clock env in
  let server = WR.Signaling.create_server () in
  let room i = "race-" ^ string_of_int i in
  for i = 0 to race_max_rounds - 1 do
    WR.Signaling.join_room server ~room_id:(room i) ~peer_id:"alice"
  done;
  let deadline = Unix.gettimeofday () +. race_budget_s in
  let stop = Atomic.make false in
  let arrived = Atomic.make 0 in
  (* Spin until both workers reached round [i], or the budget runs out. *)
  let barrier i =
    Atomic.incr arrived;
    let target = 2 * (i + 1) in
    while Atomic.get arrived < target && not (Atomic.get stop) do
      if Unix.gettimeofday () > deadline then Atomic.set stop true;
      Domain.cpu_relax ()
    done;
    not (Atomic.get stop)
  in
  (* Returns the number of rounds this worker completed. *)
  let worker op () =
    let rec go i =
      if i < race_max_rounds && barrier i then begin
        op (room i);
        go (i + 1)
      end
      else i
    in
    go 0
  in
  let joins, leaves =
    Eio.Time.with_timeout_exn clock race_timeout_s (fun () ->
      Eio.Fiber.pair
        (fun () ->
          Eio.Domain_manager.run domain_mgr
            (worker (fun room_id ->
              WR.Signaling.join_room server ~room_id ~peer_id:"bob")))
        (fun () ->
          Eio.Domain_manager.run domain_mgr
            (worker (fun room_id ->
              WR.Signaling.leave_room server ~room_id ~peer_id:"alice"))))
  in
  let finished = min joins leaves in
  let lost = ref 0 in
  for i = 0 to finished - 1 do
    if WR.Signaling.get_peers server (room i) <> ["bob"] then incr lost
  done;
  check int (Printf.sprintf "joins lost in %d rounds" finished) 0 !lost

let tests = [
  test_case "ice states" `Quick (with_eio test_webrtc_ice_states);
  test_case "peer create" `Quick (with_eio test_webrtc_peer_create);
  test_case "peer ice servers" `Quick (with_eio test_webrtc_peer_ice_servers);
  test_case "datachannel create" `Quick (with_eio test_webrtc_datachannel_create);
  test_case "create offer" `Quick (with_eio test_webrtc_create_offer);
  test_case "ice server conversion" `Quick (with_eio test_webrtc_ice_server_conversion);
  test_case "signaling encode" `Quick (with_eio test_webrtc_signaling_encode);
  test_case "signaling decode" `Quick (with_eio test_webrtc_signaling_decode);
  test_case "signaling decode error" `Quick (with_eio test_webrtc_signaling_decode_error);
  test_case "ice candidate" `Quick (with_eio test_webrtc_ice_candidate);
  test_case "routes helper" `Quick (with_eio test_webrtc_routes);
  test_case "peer id unguessable" `Quick (with_eio test_webrtc_peer_id_unguessable);
  test_case "signaling: room cleaned up on last leave" `Quick (with_eio test_signaling_room_cleanup_on_last_leave);
  test_case "signaling: room kept with remaining peer" `Quick (with_eio test_signaling_room_stays_with_remaining_peer);
  test_case "signaling: leave unknown room is noop" `Quick (with_eio test_signaling_leave_unknown_room_is_noop);
  test_case "signaling: rejoin after cleanup" `Quick (with_eio test_signaling_rejoin_after_cleanup);
  test_case "signaling: join racing last leave" `Slow test_signaling_join_races_last_leave;
]
