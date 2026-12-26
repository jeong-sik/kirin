module Url = Kirin_client.Url
module Tls_flow = Kirin_tls.Flow

type address = Eio.Net.Ipaddr.v4v6

type server = {
  tls : Tls.Config.server option;
  (* Who has come and was not accepted yet. *)
  arrivals : (Wire.socket * Eio.Net.Sockaddr.stream) Eio.Stream.t;
  stopping : unit Eio.Promise.t;
  stop : unit -> unit;
}

type t = {
  sw : Eio.Switch.t;
  time : Event_loop.time;
  authority : Authority.t Lazy.t;
  addresses : (string, address) Hashtbl.t;
  servers : (address * int, server) Hashtbl.t;
  clients : int ref;  (* how many connections there were *)
  here : address;  (* of the clients *)
}

let create ~sw time =
  {
    sw;
    time;
    authority = lazy (Authority.create ());
    addresses = Hashtbl.create 8;
    servers = Hashtbl.create 8;
    clients = ref 0;
    here = Eio.Net.Ipaddr.V4.loopback;
  }

let switch t = t.sw
let time t = t.time
let seen_from here t = { t with here }
let authority t = Authority.certificate (Lazy.force t.authority)

(* Names and addresses *)

(* No request leaves the program, so this may be any address that is not a special one,
   see {!Kirin_client.Address.is_public}. *)
let first_byte_of_public = 50
let first_byte_of_loopback = 127

let numbered first_byte n =
  let bytes = Bytes.make 4 '\000' in
  Bytes.set_uint8 bytes 0 first_byte;
  Bytes.set_uint16_be bytes 2 n;
  Eio.Net.Ipaddr.of_raw (Bytes.to_string bytes)

(* Two names have two addresses: the client says only the address to which it connects. *)
let address_of t name =
  match Hashtbl.find_opt t.addresses name with
  | Some address -> address
  | None when name = "localhost" -> Eio.Net.Ipaddr.V4.loopback
  | None ->
    let is_local = String.ends_with ~suffix:".localhost" name in
    numbered
      (if is_local then first_byte_of_loopback else first_byte_of_public)
      (Hashtbl.length t.addresses + 2)

let find t (url : Url.t) =
  let address =
    match url.host with
    | Address address -> Some address
    | Name name -> Hashtbl.find_opt t.addresses name
  in
  Option.bind address (fun address ->
    let place = address, url.port in
    Option.map (fun server -> place, server) (Hashtbl.find_opt t.servers place))

(* Connections *)

(* Operating systems give their clients ports from here on (RFC 6335 §6). *)
let first_port = 49_152
let ports = 65_536 - first_port

let next_peer t =
  let port = first_port + (!(t.clients) mod ports) in
  incr t.clients;
  `Tcp (t.here, port)

(* [flow], which closes [transport] when it is closed. *)
let closing transport (Eio.Resource.T (flow, handler)) : Wire.socket =
  let close _ = Eio.Resource.close transport in
  let bindings = Eio.Resource.H (Eio.Resource.Close, close) :: Eio.Resource.bindings handler in
  Eio.Resource.T (flow, Eio.Resource.handler bindings)

(* A new connection, which waits until the server accepts it. *)
let knock t server socket =
  let peer = next_peer t in
  let wait_for_the_server flow =
    if Eio.Promise.is_resolved server.stopping then Eio.Resource.close flow
    else Eio.Stream.add server.arrivals (flow, peer)
  in
  match server.tls with
  | None -> wait_for_the_server socket
  | Some config ->
    (* A server accepts one after the other, and must not wait for this one. *)
    Eio.Fiber.fork_daemon ~sw:t.sw (fun () ->
      (match Tls_flow.server config socket with
       | Ok tls -> wait_for_the_server (closing socket (Tls_flow.flow tls))
       | Error _ | (exception Eio.Io _) -> Eio.Resource.close socket);
      `Stop_daemon)

let arrive t url socket =
  match find t url with
  | None -> false
  | Some (_, server) ->
    knock t server socket;
    true

let connect t ~sw address port =
  match Hashtbl.find_opt t.servers (address, port) with
  | None -> raise (Eio.Net.err (Connection_failure (Refused Eio_mock.Simulated_failure)))
  | Some server ->
    let client, socket = Wire.pair () in
    Eio.Switch.on_release sw (fun () -> Eio.Resource.close client);
    knock t server socket;
    (client :> Kirin_client.Network.flow)

let network t : Kirin_client.Network.t =
  {
    look_up = (fun name -> Option.to_list (Hashtbl.find_opt t.addresses name));
    connect = (fun ~sw -> connect t ~sw);
  }

(* Servers *)

module Listening_socket = struct
  type t = (Wire.socket * Eio.Net.Sockaddr.stream) Eio.Stream.t
  type tag = [ `Generic ]

  let accept arrivals ~sw =
    let (flow, _) as arrival = Eio.Stream.take arrivals in
    Eio.Switch.on_release sw (fun () -> Eio.Resource.close flow);
    arrival

  let close _ = ()
  let listening_addr _ = `Unix "Kirin_testing"

  (* Eio asks for these since 1.6. *)
  let setsockopt _ _ _ = invalid_arg "This socket has no options" [@@warning "-32"]
  let getsockopt _ _ = invalid_arg "This socket has no options" [@@warning "-32"]
end

let listening_socket =
  let handler = Eio.Net.Pi.listening_socket (module Listening_socket) in
  fun arrivals -> Eio.Resource.T (arrivals, handler)

(* What a server does with the ones that it has not accepted when it stops. *)
let rec hang_up arrivals =
  match Eio.Stream.take_nonblocking arrivals with
  | None -> ()
  | Some (socket, _) ->
    Eio.Resource.close socket;
    hang_up arrivals

let start t ~tls ~(config : Kirin.Server.config) handler =
  let arrivals = Eio.Stream.create max_int in
  let stopping, set_stopping = Eio.Promise.create () in
  let ended, set_ended = Eio.Promise.create () in
  let { Event_loop.clock; mono_clock; _ } = t.time in
  let env =
    object
      method clock = clock
      method mono_clock = mono_clock
    end
  in
  let serve () =
    Kirin.Server.serve ~config ~stop:stopping ~env ~socket:(listening_socket arrivals) handler
  in
  let end_of_grace () =
    Eio.Promise.await stopping;
    if config.grace < infinity then Eio.Time.Mono.sleep mono_clock config.grace
    else Eio.Fiber.await_cancel ()
  in
  Eio.Fiber.fork_daemon ~sw:t.sw (fun () ->
    Eio.Fiber.first serve end_of_grace;
    Eio.Promise.resolve set_ended ();
    `Stop_daemon);
  let stop () =
    Eio.Promise.resolve set_stopping ();
    hang_up arrivals;
    Eio.Promise.await ended
  in
  { tls; arrivals; stopping; stop }

let serve t (url : Url.t) ~config ~address handler =
  let address =
    match url.host, address with
    | Address address, None | Name _, Some address -> address
    | Name name, None -> address_of t name
    | Address _, Some _ -> invalid_arg "Kirin_testing.serve: ~address is for a name"
  in
  let place = address, url.port in
  if Hashtbl.mem t.servers place then
    invalid_arg
      (Printf.sprintf "Kirin_testing.serve: somebody is at %s already" (Origin.to_string url));
  let host =
    match url.host with
    | Address address -> Format.asprintf "%a" Eio.Net.Ipaddr.pp address
    | Name name ->
      Hashtbl.replace t.addresses name address;
      name
  in
  let tls, handler =
    match url.scheme with
    | `Http -> None, handler
    | `Https ->
      ( Some (Authority.server (Lazy.force t.authority) host),
        fun req -> handler (Kirin.Request.sent_by ~scheme:`Https req) )
  in
  Hashtbl.add t.servers place (start t ~tls ~config handler)

let stop t url =
  match find t url with
  | None -> false
  | Some (place, server) ->
    Hashtbl.remove t.servers place;
    server.stop ();
    true
