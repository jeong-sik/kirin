module Extension = X509.Extension
module Algorithms = Kirin_tls.Algorithms
module Flow = Kirin_tls.Flow
module Secure = Kirin_http.Secure

type t = {
  key : X509.Private_key.t;
  certificate : X509.Certificate.t;
}

let certificate t = t.certificate

let called text =
  X509.Distinguished_name.[ Relative_distinguished_name.singleton (CN (Common_name.v text)) ]

let name = called "Authority of a test"

(* A test chooses its time, and it can be any. *)
let valid_from = Ptime.epoch
let valid_until = Option.get (Ptime.of_date (9999, 12, 31))

let get = function
  | Ok value -> value
  | Error (`Msg why) -> failwith why

let sign ~signer ~extensions subject key =
  let request = get (X509.Signing_request.create subject key) in
  X509.Signing_request.sign request ~valid_from ~valid_until ~extensions signer name
  |> Result.map_error (fun error ->
       `Msg (Format.asprintf "%a" X509.Validation.pp_signature_error error))
  |> get

let create () =
  let key = X509.Private_key.generate `P256 in
  let extensions =
    Extension.(
      singleton Basic_constraints (true, (true, None))
      |> add Key_usage (true, [ `Key_cert_sign ]))
  in
  { key; certificate = sign ~signer:key ~extensions name key }

let shown_by t host =
  let key = X509.Private_key.generate `P256 in
  let names =
    match Ipaddr.of_string host with
    | Ok address -> X509.General_name.(singleton IP [ Ipaddr.to_octets address ])
    | Error (`Msg _) -> X509.General_name.(singleton DNS [ host ])
  in
  let extensions =
    Extension.(
      singleton Basic_constraints (true, (false, None))
      |> add Subject_alt_name (false, names)
      |> add Key_usage (true, [ `Digital_signature ])
      |> add Ext_key_usage (false, [ `Server_auth ]))
  in
  [ sign ~signer:t.key ~extensions (called "Server of a test") key; t.certificate ], key

let failure : Flow.error -> Secure.failure = function
  | Not_tls -> Not_secure
  | Ended -> Ended
  | Failed _ as error -> Refused (Format.asprintf "%a" Flow.pp_error error)

let server t host : Secure.t =
  let certificates = `Single (shown_by t host) in
  let agree ~protocols =
    let config =
      get
        (Tls.Config.server ~ciphers:Algorithms.ciphers ~groups:Algorithms.groups
           ~alpn_protocols:protocols ~certificates ())
    in
    fun transport ->
      match Flow.server config transport with
      | Ok tls -> Ok { Secure.flow = Flow.flow tls; protocol = Flow.protocol tls }
      | Error error -> Error (failure error)
  in
  (* Nobody has to look for a new certificate: this one does not end. *)
  { agree; watch = (fun ~clock:_ ~on_problem:_ -> ()) }
