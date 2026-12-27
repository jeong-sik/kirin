include Oauth2_type
module Request = Kirin.Request
module Response = Kirin.Response
module Cookie = Kirin.Cookie

let ( let* ) = Result.bind

let error_message error =
  Jwt_text.one_line
    (match error with
     | Denied -> "the user did not agree"
     | Not_started -> "this browser has not started the login"
     | Refused { code; description } ->
       String.concat ": " ("the provider refused" :: code :: Option.to_list description)
     | Unreachable why -> "no answer: " ^ why
     | Bad_answer what -> what
     | Bad_id_token error -> "the id_token is not valid: " ^ Jwt.error_message error)

type provider = {
  client : client;
  cookie : Cookie.t;
  issuer : string option;  (* the [iss] of a callback, if it has one (RFC 9207) *)
  authorize_url : string;
  token_url : string;
  scopes : string list;
  secret_in : Oauth2_call.secret_in;
  find_identity : Oauth2_identity.finder;
}

(* These responses set or delete a cookie that is a secret. *)
let keep_private = Kirin.Cache_control.(set no_store)

(* {1 Going to the provider} *)

(* How long the browser keeps the cookie of a login, in seconds. *)
let max_login_time = 600
let secret_bytes = 32
let max_return_to = 2048

let make client ~name ?issuer ~authorize_url ~token_url ~scopes ~secret_in find_identity =
  let cookie =
    if String.starts_with ~prefix:"http://" client.redirect_uri then
      Cookie.make ~secure:false ~max_age:max_login_time ("oauth-" ^ name)
    else Cookie.make ~max_age:max_login_time ("__Host-oauth-" ^ name)
  in
  { client; cookie; issuer; authorize_url; token_url; scopes; secret_in; find_identity }

(* The cookie holds one secret. Its HMAC with the name of a purpose tells nothing
   about the secret, or about the HMAC for another purpose. *)
let derive secret purpose =
  Jwt_text.encode Digestif.SHA256.(to_raw_string (hmac_string ~key:secret purpose))

let state secret = derive secret "state"
let nonce secret = derive secret "nonce"
let verifier secret = derive secret "verifier"

(* RFC 7636 section 4.2. *)
let challenge verifier = Jwt_text.encode Digestif.SHA256.(to_raw_string (digest_string verifier))

let page_of_this_site page =
  if String.length page <= max_return_to && Response.is_local page then Some page else None

(* The page is in base64url, which makes every text longer by a third. Without that, a cookie
   takes three bytes for each byte of Korean text, and a browser ignores one with more than
   4096. *)
let cookie_value secret page =
  String.concat "." (secret :: Option.to_list (Option.map Jwt_text.encode page))

let secret_and_page value =
  match String.split_on_char '.' value with
  | [ secret; page ] -> (secret, Option.bind (Jwt_text.decode page) page_of_this_site)
  | _ -> (value, None)

let with_query query url =
  let separator = if String.contains url '?' then "&" else "?" in
  String.concat separator [ url; Kirin.Urlencoded.encode query ]

let start ?return_to ?(scopes = []) ?(parameters = []) provider =
  let secret = Kirin.Secure_random.random_base64url secret_bytes in
  let scope =
    match provider.scopes @ scopes with
    | [] -> []
    | scopes -> [ ("scope", String.concat " " scopes) ]
  in
  let query =
    [
      ("response_type", "code");
      ("client_id", provider.client.id);
      ("redirect_uri", provider.client.redirect_uri);
      ("state", state secret);
      ("nonce", nonce secret);
      ("code_challenge", challenge (verifier secret));
      ("code_challenge_method", "S256");
    ]
    @ scope @ parameters
  in
  Option.iter
    (fun name -> invalid_arg (Printf.sprintf "Oauth2.start: the parameter %S is there twice" name))
    (Jwt_text.repeated_name query);
  let page = Option.bind return_to page_of_this_site in
  Response.redirect (with_query query provider.authorize_url)
  |> Cookie.set provider.cookie (cookie_value secret page)
  |> keep_private

(* {1 Coming back} *)

(* The secret and the page of the login that [req] ends, if this browser has started
   it. *)
let started provider req =
  match Option.map secret_and_page (Cookie.get provider.cookie req), Request.query "state" req with
  | Some (secret, page), Some sent when Kirin.Secret.equal sent (state secret) ->
    Some (secret, page)
  | (Some _ | None), (Some _ | None) -> None

let code_of_callback provider req =
  let parameter name = Request.query name req in
  match parameter "iss", provider.issuer with
  | Some sender, Some issuer when not (String.equal sender issuer) ->
    Error (Bad_answer "the callback is from another issuer")
  | (Some _ | None), (Some _ | None) -> (
    match parameter "error", parameter "code" with
    | Some "access_denied", (Some _ | None) -> Error Denied
    | Some code, (Some _ | None) ->
      Error (Refused { code; description = parameter "error_description" })
    | None, Some code -> Ok code
    | None, None -> Error (Bad_answer "the callback has no code"))

let get_tokens http { token_url = url; client; secret_in; _ } parameters =
  Oauth2_call.get_tokens http ~url client secret_in parameters

let log_in ~now http provider secret req =
  let* code = code_of_callback provider req in
  let* tokens, id_token =
    get_tokens http provider
      [
        ("grant_type", "authorization_code");
        ("code", code);
        ("redirect_uri", provider.client.redirect_uri);
        ("code_verifier", verifier secret);
      ]
  in
  let* identity =
    provider.find_identity
      {
        Oauth2_identity.now;
        client_id = provider.client.id;
        nonce = nonce secret;
        id_token;
        get = Oauth2_call.get http ~access_token:tokens.access_token;
        get_if_allowed = Oauth2_call.get_if_allowed http ~access_token:tokens.access_token;
      }
  in
  Ok (identity, tokens)

let finish ?clock ~http provider req respond =
  let now =
    match clock with
    | Some clock -> Eio.Time.now clock
    | None -> Kirin.Time_compat.now ()
  in
  match started provider req with
  | None -> keep_private (respond (Error Not_started))
  | Some (secret, return_to) ->
    let answer req =
      log_in ~now http provider secret req
      |> Result.map (fun (identity, tokens) -> { identity; tokens; return_to })
      |> respond
    (* Also after an exception of [respond]: the provider accepts a code only once. *)
    and forget _req resp = Cookie.delete provider.cookie resp |> keep_private in
    Kirin.on_response forget answer req

let refresh ~http provider refresh_token =
  let* tokens, _ =
    get_tokens http provider [ ("grant_type", "refresh_token"); ("refresh_token", refresh_token) ]
  in
  (* RFC 6749 section 6: when no new one comes, the old one is still valid. *)
  Ok { tokens with refresh_token = Some (Option.value tokens.refresh_token ~default:refresh_token) }

(* {1 Providers} *)

let openid_scopes = [ "openid"; "email"; "profile" ]

let openid ~name ~issuer ~authorize_url ~token_url ?userinfo_url ?(scopes = openid_scopes)
    ?(trusted_audiences = []) ?(secret_in = `Header) client =
  if not (List.mem "openid" scopes) then
    invalid_arg "Oauth2.openid: without the scope \"openid\" there is no id_token";
  make client ~name ~issuer ~authorize_url ~token_url ~scopes ~secret_in
    (Oauth2_identity.openid ~issuer ~trusted_audiences ~userinfo_url)

let google client =
  make client ~name:"google" ~issuer:Oauth2_identity.google_issuer
    ~authorize_url:"https://accounts.google.com/o/oauth2/v2/auth"
    ~token_url:"https://oauth2.googleapis.com/token" ~scopes:openid_scopes ~secret_in:`Body
    Oauth2_identity.google

let microsoft ~tenant client =
  let endpoint = Printf.sprintf "https://login.microsoftonline.com/%s/oauth2/v2.0/%s" tenant in
  make client ~name:"microsoft" ~authorize_url:(endpoint "authorize") ~token_url:(endpoint "token")
    ~scopes:openid_scopes ~secret_in:`Body Oauth2_identity.microsoft

let github client =
  make client ~name:"github" ~authorize_url:"https://github.com/login/oauth/authorize"
    ~token_url:"https://github.com/login/oauth/access_token"
    ~scopes:[ "read:user"; "user:email" ]
    ~secret_in:`Body Oauth2_identity.github

let discord client =
  make client ~name:"discord" ~issuer:"https://discord.com"
    ~authorize_url:"https://discord.com/api/oauth2/authorize"
    ~token_url:"https://discord.com/api/oauth2/token"
    ~scopes:[ "identify"; "email" ]
    ~secret_in:`Body Oauth2_identity.discord

let custom ~name ~authorize_url ~token_url ~scopes ~user_url ?(secret_in = `Header) identify client =
  make client ~name ~authorize_url ~token_url ~scopes ~secret_in
    (Oauth2_identity.custom ~user_url identify)
