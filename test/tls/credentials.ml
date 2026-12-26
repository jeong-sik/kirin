(* Certificates for the tests: an authority, and what it has signed for
   [name]. *)

let name = "example.com"
let now = Ptime_clock.now
let day = Ptime.Span.v (1, 0L)

let get = function
  | Ok value -> value
  | Error (`Msg why) -> failwith why

let signed = function
  | Ok certificate -> certificate
  | Error why -> failwith (Fmt.to_to_string X509.Validation.pp_signature_error why)

let called common_name =
  X509.Distinguished_name.
    [ Relative_distinguished_name.singleton (CN (Common_name.v common_name)) ]

let sign ~extensions ~subject key ~by:(issuer, issuer_key) =
  let valid_from = Option.get (Ptime.sub_span (now ()) day) in
  let valid_until = Option.get (Ptime.add_span (now ()) day) in
  X509.Signing_request.(
    sign (get (create (called subject) key)) ~valid_from ~valid_until ~extensions issuer_key
      (called issuer))
  |> signed

let authority_name = "Test authority"
let authority_key = X509.Private_key.generate `P256

let authority =
  sign authority_key ~subject:authority_name ~by:(authority_name, authority_key)
    ~extensions:
      X509.Extension.(
        singleton Basic_constraints (true, (true, None))
        |> add Key_usage (true, [ `Key_cert_sign; `CRL_sign ]))

let key = X509.Private_key.generate `P256

let certificate =
  sign key ~subject:name ~by:(authority_name, authority_key)
    ~extensions:
      X509.Extension.(
        singleton Subject_alt_name (false, X509.General_name.(singleton DNS [ name ]))
        |> add Key_usage (true, [ `Digital_signature ])
        |> add Ext_key_usage (false, [ `Server_auth ]))

let server ?version ?alpn_protocols () =
  get
    (Tls.Config.server ?version ?alpn_protocols
       ~certificates:(`Single ([ certificate ], key))
       ())

let trust authorities =
  X509.Authenticator.chain_of_trust ~time:(fun () -> Some (now ())) authorities

let client ?version ?alpn_protocols ?(trusts = [ authority ]) () =
  get
    (Tls.Config.client ?version ?alpn_protocols ~authenticator:(trust trusts)
       ~peer_name:Domain_name.(host_exn (of_string_exn name))
       ())
