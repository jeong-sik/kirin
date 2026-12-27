module Client = Kirin_client
module Connection = Connection
module Websocket = Websocket

type t = Hosts.t

let the_year_2000 = 946_684_800.

let run ?(now = the_year_2000) fn =
  Event_loop.run ~now (fun ~sw time -> fn (Hosts.create ~sw time))

let create ~sw ~env () = Hosts.create ~sw (Event_loop.time_of env)
let now t = Eio.Time.now (Hosts.time t).clock
let sleep t seconds = (Hosts.time t).sleep seconds

(* How often [wait_until] looks, unless that would be more often than every
   [shortest_pause] seconds. *)
let looks = 10_000.
let shortest_pause = 0.001

let wait_until ?(within = 60.) t condition =
  let { Event_loop.mono_clock; _ } = Hosts.time t in
  let start = Eio.Time.Mono.now mono_clock in
  let seconds_left () =
    let passed = Mtime.span start (Eio.Time.Mono.now mono_clock) in
    within -. (Mtime.Span.to_float_ns passed /. Mtime.Span.(to_float_ns s))
  in
  let rec look_every pause =
    let left = seconds_left () in
    if left <= 0. then
      failwith
        (Printf.sprintf "Kirin_testing.wait_until: the condition is still false after %g seconds"
           within);
    sleep t (Float.min pause left);
    if not (condition ()) then look_every pause
  in
  if not (condition ()) then begin
    (* What needs no time is done afterwards. *)
    sleep t 0.;
    if not (condition ()) then look_every (Float.max shortest_pause (within /. looks))
  end

(* A line for each request would hide what goes wrong. *)
let default_config = { Kirin.Server.default_config with on_finished = ignore }

let address text =
  match Ipaddr.of_string text with
  | Ok address -> Eio.Net.Ipaddr.of_raw (Ipaddr.to_octets address)
  | Error (`Msg why) -> invalid_arg ("Kirin_testing: " ^ why)

let env t =
  let { Event_loop.clock; mono_clock; _ } = Hosts.time t in
  object
    method clock = clock
    method mono_clock = mono_clock
    method net = Eio_mock.Net.make "Kirin_testing.env"
    method domain_mgr = Eio_mock.Domain_manager.create ()
  end

let serve_socket ?address:text t origin ~notice ~grace run =
  let address = Option.map address text in
  Hosts.serve t (Origin.of_string origin) ~address ~notice ~grace run

let serve ?(config : Kirin.Server.config = default_config) ?address t origin handler =
  Kirin.Server.check config;
  let run ~tls ~leaving ~stop socket =
    Kirin.Server.serve ~config:{ config with tls } ~leaving ~stop ~env:(env t) ~socket handler
  in
  serve_socket ?address t origin ~notice:config.notice ~grace:config.grace run

let serve_by_hand ?address t origin play =
  serve_socket ?address t origin ~notice:0. ~grace:0. (fun ~tls ~leaving:_ ~stop:_ socket ->
    let play =
      match tls with
      | None -> play
      | Some (secure : Kirin_http.Secure.t) -> (
        let agree = secure.agree ~protocols:[ "http/1.1" ] in
        fun flow ->
          match agree flow with
          | Ok { flow; _ } -> play flow
          (* They have not agreed, and the client says why. *)
          | Error _ -> ())
    in
    Eio.Net.run_server socket ~on_error:raise (fun (flow : Wire.socket) _ ->
      try play (flow :> Eio.Flow.two_way_ty Eio.Resource.t)
      with End_of_file | Eio.Io _ -> ()))

let stop t origin =
  if not (Hosts.stop t (Origin.of_string origin)) then
    invalid_arg
      (Printf.sprintf "Kirin_testing.stop: nobody is at %S, or it was told to stop already" origin)

let from text t = Hosts.seen_from (address text) t

let in_pieces size t =
  if size < 1 then invalid_arg (Printf.sprintf "Kirin_testing.in_pieces: %d < 1" size);
  Hosts.in_pieces size t

let switch = Hosts.switch
let network = Hosts.network
let random = Hosts.random

let trust t =
  match Client.Trust.only (X509.Certificate.encode_pem (Hosts.authority t)) with
  | Ok trust -> trust
  | Error why -> failwith why

let client t =
  Client.create ~sw:(switch t) ~env:(env t) ~network:(network t) ~trust:(trust t)
    ~random:(random t) ()

let visitor t = Client.with_cookies (client t)

let ok = function
  | Ok value -> value
  | Error error -> failwith (Client.Error.to_string error)

let from_another_site =
  [
    "Origin", "https://another-site.example";
    "Sec-Fetch-Site", "cross-site";
    "Sec-Fetch-Mode", "navigate";
    "Sec-Fetch-Dest", "document";
  ]
