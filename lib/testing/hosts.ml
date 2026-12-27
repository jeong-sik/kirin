module Url = Kirin_client.Url

type address = Eio.Net.Ipaddr.v4v6

type server = {
  (* Who has come and was not accepted yet. *)
  arrivals : (Wire.socket * Eio.Net.Sockaddr.stream) Eio.Stream.t;
  leaving : unit Eio.Promise.t;  (* it was told to stop *)
  stopping : unit Eio.Promise.t;  (* it takes nobody any more *)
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
  portion : Wire.portion;  (* of what comes over their connections *)
  mutex : Mutex.t;  (* for [chance] *)
  chance : Random.State.t;
}

(* Any number, as long as it is the same in every run. *)
let seed = 1

let create ~sw time =
  {
    sw;
    time;
    authority = lazy (Authority.create ());
    addresses = Hashtbl.create 8;
    servers = Hashtbl.create 8;
    clients = ref 0;
    here = Eio.Net.Ipaddr.V4.loopback;
    portion = One_write;
    mutex = Mutex.create ();
    chance = Random.State.make [| seed |];
  }

let switch t = t.sw
let time t = t.time
let seen_from here t = { t with here }
let in_pieces size t = { t with portion = Bytes size }
let portion t = t.portion
let random t limit = Mutex.protect t.mutex (fun () -> Random.State.float t.chance limit)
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
  Option.bind address (fun address -> Hashtbl.find_opt t.servers (address, url.port))

(* Connections *)

(* Operating systems give their clients ports from here on (RFC 6335 §6). *)
let first_port = 49_152
let ports = 65_536 - first_port

let next_peer t =
  let port = first_port + (!(t.clients) mod ports) in
  incr t.clients;
  `Tcp (t.here, port)

(* A new connection, which waits until the server accepts it. *)
let knock t server socket =
  if Eio.Promise.is_resolved server.stopping then Eio.Resource.close socket
  else Eio.Stream.add server.arrivals (socket, next_peer t)

let arrive t url socket =
  match find t url with
  | None -> false
  | Some server ->
    knock t server socket;
    true

let connect t ~sw address port =
  match Hashtbl.find_opt t.servers (address, port) with
  | None -> raise (Eio.Net.err (Connection_failure (Refused Eio_mock.Simulated_failure)))
  | Some server ->
    let client, socket = Wire.pair ~portion:t.portion in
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

type listening_socket = [ `Generic ] Eio.Net.listening_socket_ty Eio.Resource.t

let listening_socket : Listening_socket.t -> listening_socket =
  let handler = Eio.Net.Pi.listening_socket (module Listening_socket) in
  fun arrivals -> Eio.Resource.T (arrivals, handler)

(* What a server does with the ones that it has not accepted when it stops. *)
let rec hang_up arrivals =
  match Eio.Stream.take_nonblocking arrivals with
  | None -> ()
  | Some (socket, _) ->
    Eio.Resource.close socket;
    hang_up arrivals

let start t place ~notice ~grace run =
  let arrivals = Eio.Stream.create max_int in
  let leaving, leave = Eio.Promise.create () in
  let stopping, set_stopping = Eio.Promise.create () in
  let ended, set_ended = Eio.Promise.create () in
  let sleep = Eio.Time.Mono.sleep t.time.mono_clock in
  let end_of_grace () =
    Eio.Promise.await stopping;
    if grace < infinity then sleep grace else Eio.Fiber.await_cancel ()
  in
  let serve_and_end () =
    Eio.Fiber.first
      (fun () -> run ~leaving ~stop:stopping (listening_socket arrivals))
      end_of_grace;
    Eio.Promise.resolve set_ended ();
    `Stop_daemon
  in
  let close () =
    Hashtbl.remove t.servers place;
    Eio.Promise.resolve set_stopping ();
    hang_up arrivals
  in
  let close_after_the_notice () =
    sleep notice;
    close ();
    `Stop_daemon
  in
  let stop () =
    Eio.Promise.resolve leave ();
    (* As after a signal: it goes on when nobody waits for it any more. *)
    if notice > 0. then Eio.Fiber.fork_daemon ~sw:t.sw close_after_the_notice else close ();
    Eio.Promise.await ended
  in
  Eio.Fiber.fork_daemon ~sw:t.sw serve_and_end;
  { arrivals; leaving; stopping; stop }

let serve t (url : Url.t) ~address ~notice ~grace run =
  let address =
    match url.host, address with
    | Address address, None | Name _, Some address -> address
    | Name name, None -> address_of t name
    | Address _, Some _ -> invalid_arg "Kirin_testing: ~address is for a name"
  in
  let place = address, url.port in
  if Hashtbl.mem t.servers place then
    invalid_arg (Printf.sprintf "Kirin_testing: somebody is at %s already" (Origin.to_string url));
  let host =
    match url.host with
    | Address address -> Format.asprintf "%a" Eio.Net.Ipaddr.pp address
    | Name name ->
      Hashtbl.replace t.addresses name address;
      name
  in
  let tls =
    match url.scheme with
    | `Http -> None
    | `Https -> Some (Authority.server (Lazy.force t.authority) host)
  in
  Hashtbl.add t.servers place (start t place ~notice ~grace (run ~tls))

let stop t url =
  match find t url with
  | Some server when not (Eio.Promise.is_resolved server.leaving) ->
    server.stop ();
    true
  | Some _ | None -> false
