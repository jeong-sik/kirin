(* Certificates for the tests: an authority, and what it has signed. *)

let now = Ptime_clock.now
let day = Ptime.Span.v (1, 0L)

let get = function
  | Ok value -> value
  | Error (`Msg why) -> failwith why

let subject text =
  X509.Distinguished_name.[ Relative_distinguished_name.singleton (CN (Common_name.v text)) ]

(* A certificate for the owner of [key], who is called [who]. *)
let sign ~extensions who key ~by:(signer, signing_key) =
  let request = get (X509.Signing_request.create (subject who) key) in
  (* A certificate has no parts of a second. *)
  let now = Ptime.truncate ~frac_s:0 (now ()) in
  let valid_from = Option.get (Ptime.sub_span now day)
  and valid_until = Option.get (Ptime.add_span now day) in
  match
    X509.Signing_request.sign request ~valid_from ~valid_until ~extensions signing_key
      (subject signer)
  with
  | Ok certificate -> certificate
  | Error why -> failwith (Fmt.to_to_string X509.Validation.pp_signature_error why)

type authority = {
  itself : X509.Certificate.t;
  signs : string * X509.Private_key.t;
}

let may_sign =
  X509.Extension.(
    singleton Basic_constraints (true, (true, None))
    |> add Key_usage (true, [ `Key_cert_sign; `CRL_sign ]))

(* It has signed its own certificate, unless there is one above it. *)
let authority ?above who =
  let key = X509.Private_key.generate `P256 in
  let signs = who, key in
  let by = match above with Some above -> above.signs | None -> signs in
  { itself = sign who key ~by ~extensions:may_sign; signs }

let server_for ?(key = X509.Private_key.generate `P256) host ~by =
  let extensions =
    let names = X509.General_name.(singleton DNS [ host ]) in
    X509.Extension.(
      singleton Subject_alt_name (false, names)
      |> add Key_usage (true, [ `Digital_signature ])
      |> add Ext_key_usage (false, [ `Server_auth ]))
  in
  sign host key ~by:by.signs ~extensions, key

(* What most tests need: one server, and clients that trust who has signed it. *)

let name = "example.com"
let trusted = authority "Test authority"
let certificate, key = server_for name ~by:trusted

let server ?version ?ciphers ?groups ?alpn_protocols ?(shows = [ certificate ], key) () =
  get
    (Tls.Config.server ?version ?ciphers ?groups ?alpn_protocols ~certificates:(`Single shows) ())

let client ?version ?ciphers ?groups ?alpn_protocols ?(trusts = [ trusted.itself ])
    ?(wants = name) () =
  let authenticator = X509.Authenticator.chain_of_trust ~time:(fun () -> Some (now ())) trusts in
  let peer_name, ip =
    match Ipaddr.of_string wants with
    | Ok address -> None, Some address
    | Error _ -> Some Domain_name.(host_exn (of_string_exn wants)), None
  in
  get
    (Tls.Config.client ?version ?ciphers ?groups ?alpn_protocols ~authenticator ?peer_name ?ip ())
