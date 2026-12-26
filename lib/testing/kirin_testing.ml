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

let serve ?(config = default_config) ?address:text t origin handler =
  Hosts.serve t (Origin.of_string origin) ~config ~address:(Option.map address text) handler

let stop t origin =
  if not (Hosts.stop t (Origin.of_string origin)) then
    invalid_arg (Printf.sprintf "Kirin_testing.stop: nobody is at %S" origin)

let from text t = Hosts.seen_from (address text) t
let switch = Hosts.switch

let env t =
  let { Event_loop.clock; mono_clock; _ } = Hosts.time t in
  object
    method clock = clock
    method mono_clock = mono_clock
    method net = Eio_mock.Net.make "Kirin_testing.env"
    method domain_mgr = Eio_mock.Domain_manager.create ()
  end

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
