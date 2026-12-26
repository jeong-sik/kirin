module Algorithms = Algorithms
module Certificate = Certificate
module Flow = Flow
module Secure = Kirin_http.Secure

(* A client that knows another server under this name may send its first request together
   with the hello, encrypted for that one. Nobody here can read it. This many bytes of it are
   left out, and then the client says it again (RFC 8446 §4.2.10). Without a cache of
   tickets the library makes nothing else of this number. Others allow 16 KiB. *)
let early_data_to_skip = 65536l

(* To make a configuration, the library verifies the whole chain of certificates. That is
   too much for each connection, so this keeps the last one. *)
let configuration certificate ~protocols =
  let last = Atomic.make None in
  fun () ->
    let shown = Certificate.current certificate in
    match Atomic.get last with
    | Some (its_certificate, config) when its_certificate == shown -> Ok config
    | Some _ | None ->
      Tls.Config.server ~ciphers:Algorithms.ciphers ~groups:Algorithms.groups
        ~alpn_protocols:protocols ~certificates:(`Single shown) ~zero_rtt:early_data_to_skip ()
      |> Result.map (fun config -> Atomic.set last (Some (shown, config)); config)

let failure : Flow.error -> Secure.failure = function
  | Not_tls -> Not_secure
  | Ended -> Ended
  | Failed (`Alert alert) ->
    Refused (Printf.sprintf "the client says %S" (Tls.Packet.alert_type_to_string alert))
  | Failed failure -> Refused (Tls.Engine.string_of_failure failure)

let server certificate : Secure.t =
  let agree ~protocols =
    let configuration = configuration certificate ~protocols in
    fun transport ->
      match configuration () with
      | Error (`Msg why) -> Error (Secure.Refused why)
      | Ok config -> (
        match Flow.server config transport with
        | Ok tls -> Ok { Secure.flow = Flow.flow tls; protocol = Flow.protocol tls }
        | Error error -> Error (failure error))
  and watch ~clock ~on_problem =
    Certificate.watch certificate ~clock ~on_problem:(fun error ->
      on_problem (Format.asprintf "%a" Certificate.pp_error error))
  in
  { agree; watch }
