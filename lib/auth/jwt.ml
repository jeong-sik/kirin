(** JWT (JSON Web Token) Implementation

    RFC 7519 compliant JWT encoding, decoding, and verification.
    Supports HS256 (HMAC-SHA256) algorithm.

    {b Example:}
    {[
      let secret = "my-secret-key" in
      let token = Jwt.encode ~secret
        ~payload:(`Assoc [("sub", `String "user123"); ("role", `String "admin")])
        ~exp:(Unix.time () +. 3600.) (* 1 hour *)
        () in
      match Jwt.decode ~secret token with
      | Ok payload -> (* use payload *)
      | Error msg -> (* handle error *)
    ]}
*)

(** {1 Types} *)

(** JWT algorithm *)
type algorithm = HS256 | HS384 | HS512

(** JWT header *)
type header = {
  alg : algorithm;
  typ : string;
}

(** JWT claims (standard) *)
type claims = {
  iss : string option;  (** Issuer *)
  sub : string option;  (** Subject *)
  aud : string option;  (** Audience *)
  exp : float option;   (** Expiration time *)
  nbf : float option;   (** Not before *)
  iat : float option;   (** Issued at *)
  jti : string option;  (** JWT ID *)
}

(** Decoded JWT *)
type t = {
  header : header;
  claims : claims;
  payload : Yojson.Safe.t;  (** Full payload including custom claims *)
}

(** {1 Helpers} *)

let algorithm_to_string = function
  | HS256 -> "HS256"
  | HS384 -> "HS384"
  | HS512 -> "HS512"

let algorithm_of_string = function
  | "HS256" -> Some HS256
  | "HS384" -> Some HS384
  | "HS512" -> Some HS512
  | _ -> None

(** Base64url encode (RFC 4648) *)
let base64url_encode s =
  Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet s

(** Base64url decode *)
let base64url_decode s =
  (* Add padding if needed *)
  let padded =
    let len = String.length s in
    let pad = (4 - len mod 4) mod 4 in
    s ^ String.make pad '='
  in
  Base64.decode ~alphabet:Base64.uri_safe_alphabet padded

(** HMAC signing *)
let sign ~algorithm ~secret data =
  let module H = Digestif in
  match algorithm with
  | HS256 -> H.SHA256.hmac_string ~key:secret data |> H.SHA256.to_raw_string
  | HS384 -> H.SHA384.hmac_string ~key:secret data |> H.SHA384.to_raw_string
  | HS512 -> H.SHA512.hmac_string ~key:secret data |> H.SHA512.to_raw_string

(** {1 Encoding} *)

(** Create JWT header JSON *)
let header_to_json header =
  `Assoc [
    ("alg", `String (algorithm_to_string header.alg));
    ("typ", `String header.typ);
  ]

(** Encode JWT *)
let encode ?(algorithm = HS256) ~secret ~payload ?iss ?sub ?aud ?exp ?nbf ?jti () =
  (* Build header *)
  let header = { alg = algorithm; typ = "JWT" } in
  let header_json = header_to_json header in
  let header_b64 = base64url_encode (Yojson.Safe.to_string header_json) in

  (* Add standard claims to payload *)
  let now = Unix.gettimeofday () in
  let add_claim key value acc =
    match value with
    | None -> acc
    | Some v -> (key, v) :: acc
  in
  let standard_claims =
    []
    |> add_claim "iss" (Option.map (fun s -> `String s) iss)
    |> add_claim "sub" (Option.map (fun s -> `String s) sub)
    |> add_claim "aud" (Option.map (fun s -> `String s) aud)
    |> add_claim "exp" (Option.map (fun f -> `Float f) exp)
    |> add_claim "nbf" (Option.map (fun f -> `Float f) nbf)
    |> add_claim "iat" (Some (`Float now))
    |> add_claim "jti" (Option.map (fun s -> `String s) jti)
  in

  (* Merge with custom payload *)
  let full_payload = match payload with
    | `Assoc fields -> `Assoc (standard_claims @ fields)
    | _ -> `Assoc (("data", payload) :: standard_claims)
  in
  let payload_b64 = base64url_encode (Yojson.Safe.to_string full_payload) in

  (* Sign *)
  let signing_input = header_b64 ^ "." ^ payload_b64 in
  let signature = sign ~algorithm ~secret signing_input in
  let signature_b64 = base64url_encode signature in

  header_b64 ^ "." ^ payload_b64 ^ "." ^ signature_b64

(** {1 Decoding} *)

(** Extract claims from JSON without validating them.

    A non-number [exp] / [nbf] / [iat] reads as [None]. A non-string
    [iss] / [sub] / [aud] / [jti], or a non-object [json], raises
    [Yojson.Safe.Util.Type_error]. [decode] and [decode_unsafe] do not
    use this: they return an [Error] for any wrong-typed claim. *)
let claims_of_json json =
  let open Yojson.Safe.Util in
  let get_string key = json |> member key |> to_string_option in
  let get_float key =
    match json |> member key with
    | `Float f -> Some f
    | `Int i -> Some (float_of_int i)
    | _ -> None
  in
  {
    iss = get_string "iss";
    sub = get_string "sub";
    aud = get_string "aud";
    exp = get_float "exp";
    nbf = get_float "nbf";
    iat = get_float "iat";
    jti = get_string "jti";
  }

(* JWT input is attacker-controlled: [token] can be any byte stream
   that survives the dot-split. Every step below returns a [Result]
   instead of raising, so a malformed token is a normal [Error] and
   never a 500.

   Claims are parsed, not read leniently. A claim that is present with
   the wrong JSON type is an [Error], because reading it as [None]
   would skip the [exp] / [nbf] checks and accept an expired token. *)

let invalid_claim name = Error ("Invalid claim: " ^ name)

let payload_not_object_msg = "Invalid payload: not a JSON object"

(* [null] and an absent key both mean "claim not set". Any other JSON
   shape is invalid; the wildcard also covers [`Tuple] / [`Variant],
   which exist in Yojson 2.x but not in 3.x. *)
let string_claim fields name =
  match List.assoc_opt name fields with
  | None | Some `Null -> Ok None
  | Some (`String s) -> Ok (Some s)
  | Some _ -> invalid_claim name

(* A NumericDate is a JSON number (RFC 7519 §2). Yojson also accepts
   NaN and Infinity; those are rejected, because [nan <= now] is false
   and a NaN [exp] would never expire. *)
let numeric_claim fields name =
  let finite f = if Float.is_finite f then Ok (Some f) else invalid_claim name in
  match List.assoc_opt name fields with
  | None | Some `Null -> Ok None
  | Some (`Int i) -> Ok (Some (float_of_int i))
  | Some (`Float f) -> finite f
  | Some (`Intlit s) ->
      (match float_of_string_opt s with
       | Some f -> finite f
       | None -> invalid_claim name)
  | Some _ -> invalid_claim name

let ( let* ) = Result.bind

(** Parse the standard claims of a payload. [aud] must be a single
    string: an array [aud] (allowed by RFC 7519 §4.1.3) is an [Error],
    because [claims.aud] holds one string. *)
let parse_claims = function
  | `Assoc fields ->
      let* iss = string_claim fields "iss" in
      let* sub = string_claim fields "sub" in
      let* aud = string_claim fields "aud" in
      let* exp = numeric_claim fields "exp" in
      let* nbf = numeric_claim fields "nbf" in
      let* iat = numeric_claim fields "iat" in
      let* jti = string_claim fields "jti" in
      Ok { iss; sub; aud; exp; nbf; iat; jti }
  | _ -> Error payload_not_object_msg

let parse_json ~error s =
  match Yojson.Safe.from_string s with
  | json -> Ok json
  | exception Yojson.Json_error _ -> Error error

let parse_header header_b64 =
  match base64url_decode header_b64 with
  | Error _ -> Error "Invalid header encoding"
  | Ok header_str ->
      let* header_json = parse_json ~error:"Invalid header JSON" header_str in
      let alg =
        match header_json with
        | `Assoc fields ->
            (match List.assoc_opt "alg" fields with
             | Some (`String s) -> Some s
             | _ -> None)
        | _ -> None
      in
      (match alg with
       | None -> Error "Missing or invalid alg in header"
       | Some alg_str ->
           (match algorithm_of_string alg_str with
            | None -> Error ("Unsupported algorithm: " ^ alg_str)
            | Some algorithm -> Ok algorithm))

let parse_payload payload_b64 =
  match base64url_decode payload_b64 with
  | Error _ -> Error "Invalid payload encoding"
  | Ok payload_str ->
      let* payload = parse_json ~error:"Invalid payload JSON" payload_str in
      let* claims = parse_claims payload in
      Ok (payload, claims)

(* RFC 7519 §4.1.4: the current time MUST be before [exp], so a token
   whose [exp] equals [now] has expired. [decode] and [is_expired]
   share this rule. *)
let expired_at ~now exp = exp <= now

(** Decode and verify JWT.

    [now] defaults to [Unix.gettimeofday ()]. *)
let decode ?now ~secret token =
  match String.split_on_char '.' token with
  | [header_b64; payload_b64; signature_b64] ->
      let* algorithm = parse_header header_b64 in
      let signing_input = header_b64 ^ "." ^ payload_b64 in
      let expected_sig_b64 =
        base64url_encode (sign ~algorithm ~secret signing_input)
      in
      if not (Eqaf.equal signature_b64 expected_sig_b64) then
        Error "Invalid signature"
      else
        let* payload, claims = parse_payload payload_b64 in
        let now =
          match now with
          | Some now -> now
          | None -> Unix.gettimeofday ()
        in
        (match claims.exp, claims.nbf with
         | Some exp, _ when expired_at ~now exp -> Error "Token expired"
         (* RFC 7519 §4.1.5: valid once now >= nbf. *)
         | _, Some nbf when nbf > now -> Error "Token not yet valid"
         | _ ->
             let header = { alg = algorithm; typ = "JWT" } in
             Ok { header; claims; payload })
  | _ -> Error "Invalid token format"

(** Decode without verification (for debugging).

    Parses like [decode] and returns the same header / payload / claim
    errors, but skips the signature, [exp] and [nbf] checks. *)
let decode_unsafe token =
  match String.split_on_char '.' token with
  | [header_b64; payload_b64; _] ->
      let* algorithm = parse_header header_b64 in
      let* payload, claims = parse_payload payload_b64 in
      let header = { alg = algorithm; typ = "JWT" } in
      Ok { header; claims; payload }
  | _ -> Error "Invalid token format"

(** {1 Utilities} *)

(** Get a claim value from decoded token *)
let get_claim token key =
  Yojson.Safe.Util.(token.payload |> member key)

(** Check if token is expired. Uses the same [exp <= now] rule as
    [decode]. *)
let is_expired token =
  match token.claims.exp with
  | None -> false
  | Some exp -> expired_at ~now:(Unix.gettimeofday ()) exp

(** Get subject from token *)
let subject token = token.claims.sub

(** Get remaining time until expiration *)
let time_to_expiry token =
  match token.claims.exp with
  | None -> None
  | Some exp -> Some (exp -. Unix.gettimeofday ())
