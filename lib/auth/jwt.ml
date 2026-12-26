module Schema = Kirin.Schema
module Rsa = Mirage_crypto_pk.Rsa
module P256 = Mirage_crypto_ec.P256.Dsa

let ( let* ) = Result.bind

(* {1 Keys} *)

type shared = string -> string  (* the signature of a text *)
type public = unit

type 'use key = {
  id : string option;
  algorithm : string;
  accepts : signed:string -> string -> bool;  (* the signature in base64url *)
  use : 'use;
}

let hmac (module Hash : Digestif.S) algorithm ?id secret =
  if String.length secret < Hash.digest_size then
    invalid_arg
      (Printf.sprintf "Jwt: a key for %s needs %d bytes or more" algorithm Hash.digest_size);
  let sign text = Jwt_text.encode Hash.(to_raw_string (hmac_string ~key:secret text)) in
  {
    id;
    algorithm;
    accepts = (fun ~signed signature -> Kirin.Secret.equal signature (sign signed));
    use = sign;
  }

let hs256 = hmac (module Digestif.SHA256) "HS256"
let hs384 = hmac (module Digestif.SHA384) "HS384"
let hs512 = hmac (module Digestif.SHA512) "HS512"

let with_bytes signature accepts =
  Option.fold (Jwt_text.decode signature) ~none:false ~some:accepts

let rs256 = "RS256"
let min_rsa_bits = 2048

let rsa_key ~id ~n ~e =
  let number = Mirage_crypto_pk.Z_extra.of_octets_be ?bits:None in
  let accepts key ~signed signature =
    with_bytes signature (fun signature ->
      match
        Rsa.PKCS1.verify ~hashp:(fun hash -> hash = `SHA256) ~key ~signature (`Message signed)
      with
      | is_valid -> is_valid
      (* The bytes stand for the number 0 or 1. *)
      | exception Invalid_argument _ -> false)
  in
  match Rsa.pub ~e:(number e) ~n:(number n) with
  | Ok key when Rsa.pub_bits key >= min_rsa_bits ->
    Some { id; algorithm = rs256; accepts = accepts key; use = () }
  | Error (`Msg why) when String.starts_with ~prefix:"5.4" Sys.ocaml_version -> failwith why
  | Ok _ | Error (`Msg _) -> None

let es256 = "ES256"

(* The bytes of a coordinate, and of each half of a signature. *)
let p256_bytes = 32

let p256_key ~id ~x ~y =
  let accepts key ~signed signature =
    with_bytes signature (fun signature ->
      String.length signature = 2 * p256_bytes
      && P256.verify ~key
           ( String.sub signature 0 p256_bytes,
             String.sub signature p256_bytes p256_bytes )
           Digestif.SHA256.(to_raw_string (digest_string signed)))
  in
  if String.length x <> p256_bytes || String.length y <> p256_bytes then None
  else
    (* SEC 1 section 2.3.3: a point that is not compressed starts with 4. *)
    match P256.pub_of_octets ("\004" ^ x ^ y) with
    | Ok key -> Some { id; algorithm = es256; accepts = accepts key; use = () }
    | Error _ when String.starts_with ~prefix:"5.2" Sys.ocaml_version -> failwith "no point"
    | Error _ -> None

(* RFC 7517 section 4, and RFC 7518 sections 6.2.1 and 6.3.1. *)
let public_key =
  Schema.(
    let bytes = map (fun text -> Option.to_result (Jwt_text.decode text) ~none:"no base64url") (string ()) in
    obj
      (let+ kind = field "kty" (string ())
       and+ use = field ~default:"sig" "use" (string ())
       and+ algorithm = optional_field "alg" (string ())
       and+ id = optional_field "kid" (string ())
       and+ n = optional_field "n" bytes
       and+ e = optional_field "e" bytes
       and+ curve = optional_field "crv" (string ())
       and+ x = optional_field "x" bytes
       and+ y = optional_field "y" bytes in
       let is_for name =
         String.equal use "sig" && Option.fold algorithm ~none:true ~some:(String.equal name)
       in
       match kind, (n, e), (curve, x, y) with
       | "RSA", (Some n, Some e), _ when is_for rs256 -> rsa_key ~id ~n ~e
       | "EC", _, (Some "P-256", Some x, Some y) when is_for es256 -> p256_key ~id ~x ~y
       | _ -> None))

let jwks text =
  let key_set = Schema.(obj (field "keys" (list json))) in
  let usable json = Option.join (Result.to_option (Schema.decode public_key json)) in
  match Result.map (Schema.decode key_set) (Kirin.Json.parse text) with
  | Ok (Ok keys) -> Ok (List.filter_map usable keys)
  | Ok (Error _) | Error _ -> Error `Not_a_key_set

(* {1 Signing} *)

let time = function
  | Some clock -> Eio.Time.now clock
  | None -> Kirin.Time_compat.now ()

let sign ?clock ?(typ = "JWT") key ~issuer ~audience ~valid_for claims =
  if valid_for <= 0 then invalid_arg "Jwt.sign: valid_for has to be positive";
  let now = int_of_float (time clock) in
  (* [valid_for] can be [max_int]. *)
  let expires = now + min valid_for (max_int - now) in
  let claims =
    ("iss", `String issuer) :: ("aud", `String audience)
    :: ("iat", `Int now) :: ("exp", `Int expires) :: claims
  in
  Option.iter
    (fun name -> invalid_arg (Printf.sprintf "Jwt.sign: the claim %S is there twice" name))
    (Jwt_text.repeated_name claims);
  let header =
    ("alg", `String key.algorithm) :: ("typ", `String typ)
    :: Option.fold key.id ~none:[] ~some:(fun id -> [ ("kid", `String id) ])
  in
  let part members =
    let refuse why = invalid_arg ("Jwt.sign: nobody could read this token: " ^ why) in
    match Yojson.Safe.to_string (`Assoc members) with
    (* Yojson 3 does not write a [nan], and Yojson 2 writes one that nobody can read. *)
    | exception Yojson.Json_error why -> refuse why
    | text -> (
      match Kirin.Json.parse text with
      | Ok _ -> Jwt_text.encode text
      | Error error -> refuse (Kirin.Json.error_message error))
  in
  let signed = part header ^ "." ^ part claims in
  signed ^ "." ^ key.use signed

(* {1 Verifying} *)

type error = Jwt_text.error =
  | Malformed
  | Repeated of string
  | Critical of string list
  | No_key
  | Wrong_signature
  | Wrong_type
  | Wrong_issuer
  | Wrong_audience
  | No_expiry
  | Expired
  | Not_yet_valid
  | Wrong_claims of Schema.Error.t list

let error_message error =
  Fun.id
    (match error with
     | Malformed -> "it is not a JSON Web Token"
     | Repeated name -> Printf.sprintf "it has \"%s\" twice" name
     | Critical names -> "it needs extensions that are not supported: " ^ String.concat ", " names
     | No_key -> "no key has its algorithm and its key id"
     | Wrong_signature -> "the signature is wrong"
     | Wrong_type -> "it has another type"
     | Wrong_issuer -> "it is from another issuer"
     | Wrong_audience -> "it is for somebody else"
     | No_expiry -> "it has no expiry"
     | Expired -> "it has expired"
     | Not_yet_valid -> "it is not valid yet"
     | Wrong_claims errors -> Log_text.schema_errors errors)

(* RFC 7515 section 4.1.9: a media type, for which "application/" can be left out. *)
let check_type typ header =
  let bare name =
    let name = String.lowercase_ascii name and prefix = "application/" in
    let start = String.length prefix in
    if String.starts_with ~prefix name then String.sub name start (String.length name - start)
    else name
  in
  match typ, Jwt_text.text "typ" header with
  | None, (Some _ | None) -> Ok ()
  | Some wanted, Some typ when String.equal (bare wanted) (bare typ) -> Ok ()
  | Some _, (Some _ | None) -> Error Wrong_type

let check_signature keys { Jwt_text.header; signed; signature; payload = _ } =
  let algorithm = Jwt_text.text "alg" header and id = Jwt_text.text "kid" header in
  let may_have_signed key =
    Option.equal String.equal algorithm (Some key.algorithm)
    &&
    match id, key.id with
    | Some id, Some key_id -> String.equal id key_id
    | None, (Some _ | None) | Some _, None -> true
  in
  match List.filter may_have_signed keys with
  | [] -> Error No_key
  | keys when List.exists (fun key -> key.accepts ~signed signature) keys -> Ok ()
  | _ :: _ -> Error Wrong_signature

let default_leeway = 60

let verify ?clock ?(leeway = default_leeway) ?(require_exp = true) ?typ keys ~issuer ~audience
    schema token =
  let* parts = Jwt_text.parse token in
  let* () = check_type typ parts.header in
  let* () = check_signature keys parts in
  let* claims = Jwt_text.claims parts in
  let* () =
    Jwt_text.check claims ~now:(time clock) ~leeway ~require_exp ~issuer
      ~is_audience:(List.mem audience)
  in
  Schema.decode schema (`Assoc claims) |> Result.map_error (fun errors -> Wrong_claims errors)
