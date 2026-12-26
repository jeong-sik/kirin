(* Certificates that the tests make: an authority, and what it has signed. All of them
   are valid on [today], from a day before until a day after. *)

let get = function
  | Ok value -> value
  | Error (`Msg why) -> failwith why

(* 2026-12-26 12:00:00 UTC, in seconds. *)
let today = 1_798_286_400.
let a_day = 86_400.
let ptime seconds = Option.get (Ptime.of_float_s seconds)

let subject text =
  X509.Distinguished_name.[ Relative_distinguished_name.singleton (CN (Common_name.v text)) ]

(* A certificate for the owner of [key], who is called [who]. *)
let sign ~extensions who key ~by:(signer, signing_key) =
  let request = get (X509.Signing_request.create (subject who) key) in
  match
    X509.Signing_request.sign request
      ~valid_from:(ptime (today -. a_day))
      ~valid_until:(ptime (today +. a_day))
      ~extensions signing_key (subject signer)
  with
  | Ok certificate -> certificate
  | Error why -> failwith (Fmt.to_to_string X509.Validation.pp_signature_error why)

type authority = {
  signs : string * X509.Private_key.t;
  pem : string;  (* its own certificate, for clients that trust it *)
}

let authority who =
  let key = X509.Private_key.generate `P256 in
  let extensions =
    X509.Extension.(
      singleton Basic_constraints (true, (true, None))
      |> add Key_usage (true, [ `Key_cert_sign; `CRL_sign ]))
  in
  let certificate = sign who key ~by:(who, key) ~extensions in
  { signs = who, key; pem = X509.Certificate.encode_pem certificate }

(* What a server shows: a certificate for [host], a name or an IP address, and its key. *)
let server_for host ~by =
  let key = X509.Private_key.generate `P256 in
  let names =
    match Ipaddr.of_string host with
    | Ok address -> X509.General_name.(singleton IP [ Ipaddr.to_octets address ])
    | Error _ -> X509.General_name.(singleton DNS [ host ])
  in
  let extensions =
    X509.Extension.(
      singleton Subject_alt_name (false, names)
      |> add Basic_constraints (true, (false, None))
      |> add Key_usage (true, [ `Digital_signature ])
      |> add Ext_key_usage (false, [ `Server_auth ]))
  in
  sign host key ~by:by.signs ~extensions, key

let trusted = authority "Test authority"
let certificate = server_for "server.test" ~by:trusted
