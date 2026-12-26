module Algorithms = Kirin_tls.Algorithms

type t = {
  trust : Trust.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  fibers : Fibers.t;
  mutex : Mutex.t;  (* for [authenticator] *)
  (* While the authorities are read, and once they are known. After a failure it is [None]
     again: what was missing may be there for the next connection. *)
  mutable authenticator : (X509.Authenticator.t, string) result Eio.Promise.t option;
}

let create fibers trust ~clock =
  let clock = (clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  { trust; clock; fibers; mutex = Mutex.create (); authenticator = None }

let read_authorities t set_result =
  let time () = Ptime.of_float_s (Eio.Time.now t.clock) in
  let result =
    Result.map
      (fun authorities -> X509.Authenticator.chain_of_trust ~time authorities)
      (Trust.authorities t.trust)
  in
  if Result.is_error result then
    Mutex.protect t.mutex (fun () -> t.authenticator <- None);
  Eio.Promise.resolve set_result result

(* A fiber of the client reads the authorities, for all requests that wait for them.
   Nothing can cancel that, but a request can stop waiting. *)
let authenticator t =
  let result, set_result = Eio.Promise.create () in
  let running =
    Mutex.protect t.mutex (fun () ->
      let running = t.authenticator in
      if Option.is_none running then t.authenticator <- Some result;
      running)
  in
  if Option.is_none running then
    Fibers.start t.fibers (fun () -> read_authorities t set_result);
  Eio.Promise.await (Option.value running ~default:result)

(* The only one that this client speaks. *)
let protocols = [ "http/1.1" ]

(* Without the name and the address nobody would check whom the certificate is for. *)
let config authenticator (host : Url.host) =
  let peer_name, ip =
    match host with
    (* For https, [Url] takes only names for which this works. *)
    | Name name -> Some Domain_name.(host_exn (of_string_exn name)), None
    | Address address -> None, Some (Ipaddr.of_octets_exn (address :> string))
  in
  match
    Tls.Config.client ~authenticator ~ciphers:Algorithms.ciphers ~groups:Algorithms.groups
      ~alpn_protocols:protocols ?peer_name ?ip ()
  with
  | Ok config -> config
  | Error (`Msg why) -> invalid_arg ("Kirin_client: " ^ why)

let start t host transport =
  match authenticator t with
  | Error why -> Error (Error.No_authorities why)
  | Ok authenticator -> (
    match Kirin_tls.Flow.client (config authenticator host) (Transport.flow transport) with
    | Ok tls -> Ok tls
    | Error (Failed (`Error (`AuthenticationFailure why))) -> Error (Error.Untrusted why)
    | Error error -> Error (Error.No_tls error)
    | exception (Eio.Io _ as exn) -> Error (Error.Cannot_connect exn))
