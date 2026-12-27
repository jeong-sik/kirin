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

let serve_socket ?address:text t origin ~grace run =
  Hosts.serve t (Origin.of_string origin) ~address:(Option.map address text) ~grace run

let serve ?(config : Kirin.Server.config = default_config) ?address t origin handler =
  serve_socket ?address t origin ~grace:config.grace (fun ~tls ~stop socket ->
    Kirin.Server.serve ~config:{ config with tls } ~stop ~env:(env t) ~socket handler)

let serve_by_hand ?address t origin play =
  serve_socket ?address t origin ~grace:0. (fun ~tls ~stop:_ socket ->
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
    invalid_arg (Printf.sprintf "Kirin_testing.stop: nobody is at %S" origin)

let from text t = Hosts.seen_from (address text) t
let switch = Hosts.switch
let network = Hosts.network

let trust t =
  match Client.Trust.only (X509.Certificate.encode_pem (Hosts.authority t)) with
  | Ok trust -> trust
  | Error why -> failwith why

let client t =
  Client.create ~sw:(switch t) ~env:(env t) ~network:(network t) ~trust:(trust t) ()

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
