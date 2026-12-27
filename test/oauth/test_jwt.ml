(** JSON Web Tokens. {!Jwt_tokens} has those that other programs have signed. *)

open Alcotest
open Auth_support
module Jwt = Kirin_oauth.Jwt
module Schema = Kirin.Schema

let error = testable (fun ppf error -> Fmt.string ppf (Jwt.error_message error)) ( = )
let outcome = result string error
let subject = Schema.(obj (field "sub" (string ~min_length:1 ())))

(* What the claim "sub" of [token] is, or why it is refused. *)
let verify ?(now = 1000.) ?leeway ?require_exp ?typ ?(issuer = "me") ?(audience = "you") keys token =
  Jwt.verify ~clock:(at now) ?leeway ?require_exp ?typ keys ~issuer ~audience subject token

(* {1 Tokens by hand}

   This does not use [Jwt.sign], so that it can write what that refuses. *)

let secret = String.make 32 's'
let key = Jwt.hs256 secret
let base64url = Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet

let sign_text ?(secret = secret) text =
  text ^ "." ^ base64url Digestif.SHA256.(to_raw_string (hmac_string ~key:secret text))

let token ?secret ?(header = {|{"alg":"HS256"}|}) claims =
  sign_text ?secret (base64url header ^ "." ^ base64url claims)

(* Claims that are accepted, with more members in front of them. *)
let good_claims ?(more = "") () =
  Printf.sprintf {|{%s"iss":"me","aud":"you","exp":2000,"sub":"ann"}|} more

let accepted = Ok "ann"

(* {1 Tokens of others} *)

let decoded text =
  match Base64.decode ~pad:false ~alphabet:Base64.uri_safe_alphabet text with
  | Ok bytes -> bytes
  | Error (`Msg why) -> fail why

let public_keys text =
  match Jwt.jwks text with
  | Ok keys -> keys
  | Error `Not_a_key_set -> fail "not a key set"

(* The letter in the middle of the signature is another one. *)
let with_wrong_signature token =
  let at = (String.rindex token '.' + String.length token) / 2 in
  String.mapi (fun i c -> if i <> at then c else if c = 'A' then 'B' else 'A') token

(* These tokens have no audience, which is looked at after the signature. *)
let test_rfc_7515 () =
  let check_token keys what token =
    let verify = verify ~now:1_300_819_379. ~issuer:"joe" keys in
    check outcome what (Error Jwt.Wrong_audience) (verify token);
    check outcome (what ^ ", changed") (Error Jwt.Wrong_signature)
      (verify (with_wrong_signature token))
  in
  check_token [ Jwt.hs256 (decoded Jwt_tokens.rfc_secret) ] "HS256" Jwt_tokens.rfc_hs256;
  let keys = public_keys Jwt_tokens.rfc_keys in
  check_token keys "RS256" Jwt_tokens.rfc_rs256;
  check_token keys "ES256" Jwt_tokens.rfc_es256

let from_openssl ?(now = Jwt_tokens.signed_at) token =
  verify ~now ~issuer:Jwt_tokens.issuer ~audience:Jwt_tokens.audience
    (public_keys Jwt_tokens.keys) token

let test_openssl () =
  check outcome "RS256" (Ok "user-1") (from_openssl Jwt_tokens.rs256);
  check outcome "ES256" (Ok "user-1") (from_openssl Jwt_tokens.es256);
  List.iter
    (fun token ->
      check outcome "changed" (Error Jwt.Wrong_signature) (from_openssl (with_wrong_signature token)))
    [ Jwt_tokens.rs256; Jwt_tokens.es256 ];
  check outcome "a signature in DER" (Error Jwt.Wrong_signature) (from_openssl Jwt_tokens.es256_in_der);
  check outcome "too late" (Error Jwt.Expired)
    (from_openssl ~now:(Jwt_tokens.signed_at +. 3660.) Jwt_tokens.rs256)

let test_key_sets () =
  check int "keys that can be used" 2 (List.length (public_keys Jwt_tokens.keys));
  check outcome "a short RSA key" (Error Jwt.No_key) (from_openssl Jwt_tokens.short_key);
  check outcome "a key for encryption" (Error Jwt.No_key) (from_openssl Jwt_tokens.wrong_use);
  check int "keys of other kinds" 0
    (List.length
       (public_keys
          {|{"keys":[{"kty":"OKP","crv":"Ed25519","x":"11qYAYKxCrfVS_7TyWQHOg7hcvPapiMlrwIaaPcHURo"},
            {"kty":"oct","k":"c2VjcmV0"}, {"kty":"EC","crv":"P-256","x":"AAAA","y":"AAAA"},
            {"kty":"RSA","n":"***","e":"AQAB"}, 7]}|}));
  List.iter
    (fun text ->
      match Jwt.jwks text with
      | Error `Not_a_key_set -> ()
      | Ok _ -> failf "%S was read as a key set" text)
    [ ""; "[]"; "{}"; {|{"keys":{}}|}; "<html>" ]

(* The library refuses these numbers, although they have the right size. *)
let test_impossible_keys () =
  let rsa ~last ~exponent =
    Printf.sprintf {|{"kty":"RSA","n":"%s","e":"%s"}|}
      (base64url ("\x80" ^ String.make 254 '\000' ^ last))
      (base64url exponent)
  and point ~x ~y =
    let coordinate c = base64url (String.make 32 c) in
    Printf.sprintf {|{"kty":"EC","crv":"P-256","x":"%s","y":"%s"}|} (coordinate x) (coordinate y)
  in
  let count what wanted key =
    check int what wanted (List.length (public_keys (Printf.sprintf {|{"keys":[%s]}|} key)))
  in
  count "an odd modulus" 1 (rsa ~last:"\001" ~exponent:"\001\000\001");
  count "an even one" 0 (rsa ~last:"\002" ~exponent:"\001\000\001");
  count "the exponent 1" 0 (rsa ~last:"\001" ~exponent:"\001");
  count "a point beside the curve" 0 (point ~x:'\001' ~y:'\001');
  count "a number that is too large" 0 (point ~x:'\255' ~y:'\001')

(* A signature that stands for the number 0 or 1 is the same after RSA. *)
let test_trivial_signatures () =
  let with_signature token bytes =
    String.sub token 0 (String.rindex token '.' + 1) ^ base64url bytes
  in
  let zeros n = String.make n '\000' in
  List.iter
    (fun (what, token, signature) ->
      check outcome what (Error Jwt.Wrong_signature) (from_openssl (with_signature token signature)))
    [
      "RSA: 0", Jwt_tokens.rs256, zeros 256;
      "RSA: 1", Jwt_tokens.rs256, zeros 255 ^ "\001";
      "RSA: more than the modulus", Jwt_tokens.rs256, String.make 256 '\255';
      "RSA: nothing", Jwt_tokens.rs256, "";
      "P-256: 0", Jwt_tokens.es256, zeros 64;
      "P-256: more than the order", Jwt_tokens.es256, String.make 64 '\255';
      "P-256: nothing", Jwt_tokens.es256, "";
    ]

(* {1 Which key} *)

let test_algorithm () =
  let claims = good_claims () in
  check outcome "as it should be" accepted (verify [ key ] (token claims));
  let unsigned header = base64url header ^ "." ^ base64url claims ^ "." in
  List.iter
    (fun header -> check outcome header (Error Jwt.No_key) (verify [ key ] (unsigned header)))
    [ {|{"alg":"none"}|}; {|{"alg":"None"}|}; {|{"alg":""}|}; {|{}|}; {|{"alg":null}|} ];
  check outcome "another hash" (Error Jwt.No_key)
    (verify [ key ] (token ~header:{|{"alg":"HS512"}|} claims));
  (* Whoever has the public key uses it as the secret of an HMAC. *)
  check outcome "HMAC with a public key" (Error Jwt.No_key)
    (verify (public_keys Jwt_tokens.keys) (token ~secret:Jwt_tokens.keys claims));
  check outcome "HMAC, and the header says RS256" (Error Jwt.Wrong_signature)
    (verify (public_keys Jwt_tokens.keys)
       (token ~secret:Jwt_tokens.keys ~header:{|{"alg":"RS256"}|} claims))

let test_key_ids () =
  let old = Jwt.hs256 ~id:"old" (String.make 32 'o') and new_ = Jwt.hs256 ~id:"new" secret in
  let token kid =
    token (good_claims ()) ~header:(Printf.sprintf {|{"alg":"HS256"%s}|} kid)
  in
  let of_new = token {|,"kid":"new"|} in
  check outcome "the key with this id" accepted (verify [ old; new_ ] of_new);
  check outcome "it is gone" (Error Jwt.No_key) (verify [ old ] of_new);
  check outcome "signed with another key" (Error Jwt.Wrong_signature)
    (verify [ old; new_ ] (token {|,"kid":"old"|}));
  check outcome "no id: every key" accepted (verify [ old; new_ ] (token ""));
  check outcome "a key without an id" accepted (verify [ Jwt.hs256 secret ] of_new)

let test_key_length () =
  List.iter
    (fun (name, make, length) ->
      ignore (make (String.make length 'k') : Jwt.shared Jwt.key);
      match make (String.make (length - 1) 'k') with
      | (_ : Jwt.shared Jwt.key) -> failf "%s: %d bytes were enough" name (length - 1)
      | exception Invalid_argument message ->
        check bool "the key is not in the message" false (contains message "kk"))
    [
      "HS256", (fun secret -> Jwt.hs256 secret), 32;
      "HS384", (fun secret -> Jwt.hs384 secret), 48;
      "HS512", (fun secret -> Jwt.hs512 secret), 64;
    ]

(* {1 The text} *)

let test_malformed () =
  let good = token (good_claims ()) in
  let header, rest =
    let i = String.index good '.' in
    String.sub good 0 i, String.sub good i (String.length good - i)
  in
  List.iter
    (fun text -> check outcome text (Error Jwt.Malformed) (verify [ key ] text))
    [
      ""; "."; ".."; "a.b"; good ^ "."; header; "*" ^ good;
      (* Padding, and a letter that is left over. *)
      header ^ "=" ^ rest; header ^ "A" ^ rest;
      token "7"; token {|["sub"]|}; token "{"; token {|{"sub":"ann",}|};
      token ~header:"7" (good_claims ());
    ];
  check outcome "padding after the signature" (Error Jwt.Wrong_signature) (verify [ key ] (good ^ "="));
  check outcome "a space" (Error Jwt.Wrong_signature) (verify [ key ] (good ^ " "))

(* Every change of one letter is noticed, wherever it is. *)
let test_every_letter () =
  let good = token (good_claims ()) in
  String.iteri
    (fun i c ->
      let changed = String.mapi (fun j d -> if i <> j then d else if c = 'x' then 'y' else 'x') good in
      match verify [ key ] changed with
      | Error _ -> ()
      | Ok _ -> failf "letter %d can be another one: %s" i changed)
    good

let test_repeated () =
  check outcome "a claim" (Error (Jwt.Repeated "sub"))
    (verify [ key ] (token (good_claims ~more:{|"sub":"bob",|} ())));
  check outcome "a claim that nobody asked for" (Error (Jwt.Repeated "x"))
    (verify [ key ] (token (good_claims ~more:{|"x":1,"y":2,"x":1,|} ())));
  check outcome "in the header" (Error (Jwt.Repeated "alg"))
    (verify [ key ] (token ~header:{|{"alg":"none","alg":"HS256"}|} (good_claims ())))

let test_critical () =
  let with_crit crit =
    verify [ key ]
      (token (good_claims ()) ~header:(Printf.sprintf {|{"alg":"HS256","crit":%s,"b64":false}|} crit))
  in
  check outcome "an extension" (Error (Jwt.Critical [ "b64"; "exp" ])) (with_crit {|["b64","exp"]|});
  check outcome "no names" (Error (Jwt.Critical [])) (with_crit "[]");
  check outcome "a number" (Error (Jwt.Critical [ "7" ])) (with_crit "[7]");
  check outcome "no list" (Error Jwt.Malformed) (with_crit {|"b64"|})

(* Some of the names come out of the token, and nobody has looked at its signature yet. *)
let test_messages () =
  let missing = { Schema.Error.path = [ "a\nb" ]; code = Required } in
  check_messages
    (List.map Jwt.error_message
       Jwt.
         [ Malformed; Repeated "a\nb"; Critical [ "a\nb" ]; No_key; Wrong_signature; Wrong_type;
           Wrong_issuer; Wrong_audience; No_expiry; Expired; Not_yet_valid; Wrong_claims [ missing ] ])

let test_type () =
  let with_typ typ = token (good_claims ()) ~header:(Printf.sprintf {|{"alg":"HS256"%s}|} typ) in
  let access = with_typ {|,"typ":"at+jwt"|} in
  check outcome "nobody asks" accepted (verify [ key ] access);
  let verify = verify ~typ:"at+jwt" [ key ] in
  check outcome "the right one" accepted (verify access);
  check outcome "in full, and in upper case" accepted (verify (with_typ {|,"typ":"application/AT+JWT"|}));
  check outcome "another one" (Error Jwt.Wrong_type) (verify (with_typ {|,"typ":"JWT"|}));
  check outcome "none" (Error Jwt.Wrong_type) (verify (with_typ ""))

(* {1 The claims} *)

let test_issuer_and_audience () =
  let claims more = token (Printf.sprintf {|{%s"exp":2000,"sub":"ann"}|} more) in
  List.iter
    (fun (more, wanted) -> check outcome more wanted (verify [ key ] (claims more)))
    [
      {|"iss":"me","aud":"you",|}, accepted;
      {|"iss":"me","aud":["him","you"],|}, accepted;
      {|"iss":"he","aud":"you",|}, Error Jwt.Wrong_issuer;
      {|"iss":["me"],"aud":"you",|}, Error Jwt.Wrong_issuer;
      {|"aud":"you",|}, Error Jwt.Wrong_issuer;
      {|"iss":"me","aud":"him",|}, Error Jwt.Wrong_audience;
      {|"iss":"me","aud":["him",7],|}, Error Jwt.Wrong_audience;
      {|"iss":"me","aud":[],|}, Error Jwt.Wrong_audience;
      {|"iss":"me",|}, Error Jwt.Wrong_audience;
    ]

let test_times () =
  let claims times = token (Printf.sprintf {|{"iss":"me","aud":"you","sub":"ann"%s}|} times) in
  let at now ?leeway ?require_exp what wanted times =
    check outcome (Printf.sprintf "%s at %g" what now) wanted
      (verify ~now ?leeway ?require_exp [ key ] (claims times))
  in
  let until = {|,"exp":1000|} and from = {|,"exp":2000,"nbf":1000|} in
  at 999. "before the end" accepted until;
  at 1059. "a minute is allowed" accepted until;
  at 1060. "after it" (Error Jwt.Expired) until;
  at 999. ~leeway:0 "no leeway, before" accepted until;
  at 1000. ~leeway:0 "no leeway, after" (Error Jwt.Expired) until;
  at 1000.25 ~leeway:0 "half a second" accepted {|,"exp":1000.5|};
  at 1000.5 ~leeway:0 "half a second" (Error Jwt.Expired) {|,"exp":1000.5|};
  at 940. "from" accepted from;
  at 939. "too early" (Error Jwt.Not_yet_valid) from;
  at 0. "no end" (Error Jwt.No_expiry) "";
  at 0. ~require_exp:false "no end, which is wanted" accepted "";
  at 1060. ~require_exp:false "an end counts also then" (Error Jwt.Expired) until;
  at 0. "a text" (Error Jwt.Malformed) {|,"exp":"2000"|};
  at 0. "null" (Error Jwt.Malformed) {|,"exp":null|}

let test_schema () =
  let without_subject = token {|{"iss":"me","aud":"you","exp":2000}|} in
  match verify [ key ] without_subject with
  | Error (Jwt.Wrong_claims [ { path = [ "sub" ]; code = Required } ]) -> ()
  | Ok subject -> failf "a user %S without a name" subject
  | Error error -> fail (Jwt.error_message error)

(* {1 Signing} *)

let test_sign () =
  let sign ?typ key claims =
    Jwt.sign ~clock:(at 1000.) ?typ key ~issuer:"me" ~audience:"you" ~valid_for:60 claims
  in
  let claims = [ "sub", `String "ann" ] in
  List.iter
    (fun (what, key) ->
      let token = sign key claims in
      check outcome what accepted (verify [ key ] token);
      check outcome (what ^ ", until") accepted (verify ~now:1059. ~leeway:0 [ key ] token);
      check outcome (what ^ ", after") (Error Jwt.Expired) (verify ~now:1060. ~leeway:0 [ key ] token))
    [
      "HS256", Jwt.hs256 secret;
      "HS384", Jwt.hs384 (String.make 48 's');
      "HS512", Jwt.hs512 ~id:"a" (String.make 64 's');
    ];
  let part n token =
    decoded (List.nth (String.split_on_char '.' token) n)
  in
  check string "the header" {|{"alg":"HS256","typ":"at+jwt","kid":"k1"}|}
    (part 0 (sign ~typ:"at+jwt" (Jwt.hs256 ~id:"k1" secret) claims));
  check string "the claims" {|{"iss":"me","aud":"you","iat":1000,"exp":1060,"sub":"ann"}|}
    (part 1 (sign key claims));
  let refused what valid_for claims =
    match Jwt.sign key ~issuer:"me" ~audience:"you" ~valid_for claims with
    | exception Invalid_argument _ -> ()
    | (_ : string) -> failf "%s was signed" what
  in
  refused "no time" 0 claims;
  refused "a claim twice" 60 [ "a", `Int 1; "a", `Int 1 ];
  refused "another expiry" 60 [ "exp", `Int max_int ]

(* [verify] can read whatever [sign] makes. *)
let test_unreadable () =
  let sign ?typ ?(key = key) ?(valid_for = 60) more =
    Jwt.sign ~clock:(at 1000.) ?typ key ~issuer:"me" ~audience:"you" ~valid_for
      (("sub", `String "ann") :: more)
  in
  let rec nested levels = if levels = 0 then `Null else `List [ nested (levels - 1) ] in
  let is_signed (_, make) =
    match make () with (_ : string) -> true | exception Invalid_argument _ -> false
  in
  check (list string) "what is signed" [ "128 levels" ]
    (List.map fst
       (List.filter is_signed
          [
            "a text that is not UTF-8", (fun () -> sign [ "a", `String "\xff" ]);
            "not a number", (fun () -> sign [ "a", `Float Float.nan ]);
            "128 levels", (fun () -> sign [ "a", nested 127 ]);
            "129 levels", (fun () -> sign [ "a", nested 128 ]);
            "a type that is not UTF-8", (fun () -> sign ~typ:"\xff" []);
            "a key id that is not UTF-8", (fun () -> sign ~key:(Jwt.hs256 ~id:"\xff" secret) []);
          ]));
  check outcome "128 levels" accepted (verify [ key ] (sign [ "a", nested 127 ]));
  check outcome "for ever" accepted (verify [ key ] (sign ~valid_for:max_int []))

let () =
  run "Kirin_oauth.Jwt"
    [
      ( "tokens of others",
        [
          test_case "RFC 7515" `Quick test_rfc_7515;
          test_case "OpenSSL" `Quick test_openssl;
          test_case "key sets" `Quick test_key_sets;
          test_case "impossible keys" `Quick test_impossible_keys;
          test_case "trivial signatures" `Quick test_trivial_signatures;
        ] );
      ( "keys",
        [
          test_case "the algorithm is that of the key" `Quick test_algorithm;
          test_case "ids" `Quick test_key_ids;
          test_case "length" `Quick test_key_length;
        ] );
      ( "text",
        [
          test_case "malformed" `Quick test_malformed;
          test_case "every letter counts" `Quick test_every_letter;
          test_case "a name twice" `Quick test_repeated;
          test_case "critical extensions" `Quick test_critical;
          test_case "type" `Quick test_type;
          test_case "messages" `Quick test_messages;
        ] );
      ( "claims",
        [
          test_case "issuer and audience" `Quick test_issuer_and_audience;
          test_case "times" `Quick test_times;
          test_case "schema" `Quick test_schema;
        ] );
      ( "signing",
        [ test_case "sign" `Quick test_sign; test_case "unreadable" `Quick test_unreadable ] );
    ]
