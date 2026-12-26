module Algorithms = Kirin_tls.Algorithms

type t = { authenticator : (X509.Authenticator.t, string) result Eio.Lazy.t }

let create trust ~clock =
  let time () = Ptime.of_float_s (Eio.Time.now clock) in
  let authenticator () =
    Result.map
      (fun authorities -> X509.Authenticator.chain_of_trust ~time authorities)
      (Trust.authorities trust)
  in
  { authenticator = Eio.Lazy.from_fun ~cancel:`Restart authenticator }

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
  match Eio.Lazy.force t.authenticator with
  | Error why -> Error (Error.No_authorities why)
  | Ok authenticator -> (
    match Kirin_tls.Flow.client (config authenticator host) (Transport.flow transport) with
    | Ok tls -> Ok tls
    | Error (Failed (`Error (`AuthenticationFailure why))) -> Error (Error.Untrusted why)
    | Error error -> Error (Error.No_tls error)
    | exception (Eio.Io _ as exn) -> Error (Error.Cannot_connect exn))
