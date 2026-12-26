open Oauth2_type
module Schema = Kirin.Schema

let ( let* ) = Result.bind
let optional = Oauth2_call.optional

type evidence = {
  now : float;
  client_id : string;
  nonce : string;
  id_token : string option;
  get : string -> (Yojson.Safe.t, error) result;
  get_if_allowed : string -> (Yojson.Safe.t option, error) result;
}

type finder = evidence -> (identity, error) result

(* {1 OpenID Connect} *)

let leeway = 60

(* Whether the token is for this client, and for nobody else but [trusted]. In [azp] it says
   to whom it was issued. *)
let is_for client_id ~trusted claims audiences =
  List.mem client_id audiences
  && List.for_all (fun audience -> List.mem audience (client_id :: trusted)) audiences
  && Option.fold (List.assoc_opt "azp" claims) ~none:true
       ~some:(Yojson.Safe.equal (`String client_id))

(* The claims of the id_token. OpenID Connect Core, 3.1.3.7. *)
let claims_of_token ?(trusted_audiences = []) ~issuer_of { now; client_id; nonce; id_token; _ } =
  let* token = Option.to_result id_token ~none:(Bad_answer "the provider sent no id_token") in
  let* claims =
    Result.map_error
      (fun error -> Bad_id_token error)
      (let* parts = Jwt_text.parse token in
       let* claims = Jwt_text.claims parts in
       let* issuer = Option.to_result (issuer_of claims) ~none:Jwt_text.Wrong_issuer in
       let is_audience = is_for client_id ~trusted:trusted_audiences claims in
       let* () = Jwt_text.check claims ~now ~leeway ~require_exp:true ~issuer ~is_audience in
       Ok claims)
  in
  match Jwt_text.text "nonce" claims with
  | Some sent when Kirin.Secret.equal sent nonce -> Ok claims
  | Some _ | None -> Error (Bad_answer "the id_token is not for this login")

(* What the id_token has too stays as it is there. But [email_verified] is about the address
   next to it, and does not count for another one. Kakao sends the address in both, and
   [email_verified] only in [info]. *)
let with_info info claims =
  let without_verified = List.filter (fun (name, _) -> name <> "email_verified") in
  let claims, info =
    match List.assoc_opt "email" claims, List.assoc_opt "email" info with
    | None, (Some _ | None) -> (without_verified claims, info)
    | Some address, Some same when Yojson.Safe.equal address same -> (claims, info)
    | Some _, (Some _ | None) -> (claims, without_verified info)
  in
  claims @ List.filter (fun (name, _) -> not (List.mem_assoc name claims)) info

(* OpenID Connect Core, 5.3.2. *)
let add_user_info url { get; _ } claims =
  let is_same_user info =
    Option.equal String.equal (Jwt_text.text "sub" info) (Jwt_text.text "sub" claims)
  in
  let* info = get url in
  match info with
  | `Assoc info when is_same_user info -> Ok (with_info info claims)
  | _ -> Error (Bad_answer (url ^ " answered for another user"))

(* OpenID Connect Core, 5.1. *)
let identity_of_claims =
  Schema.(
    obj
      (let+ issuer = field "iss" (string ())
       and+ subject = field "sub" (string ~min_length:1 ())
       and+ address = optional "email" (string ())
       and+ verified = optional "email_verified" json
       and+ name = optional "name" (string ())
       and+ picture = optional "picture" (string ()) in
       (* The standard has a boolean. Some providers, such as Amazon Cognito, send a text. *)
       let verified =
         match verified with
         | Some (`Bool true | `String "true") -> true
         | Some _ | None -> false
       in
       let email = Option.map (fun address -> { address; verified }) address in
       fun claims -> { issuer; subject; email; name; picture; claims }))

let read what schema json =
  let* identity = Oauth2_call.read what schema json in
  Ok (identity json)

let of_claims claims = read "the provider" identity_of_claims (`Assoc claims)

let openid ~issuer ~trusted_audiences ~userinfo_url evidence =
  let* claims = claims_of_token ~trusted_audiences ~issuer_of:(fun _ -> Some issuer) evidence in
  let* claims =
    match userinfo_url with
    | Some url -> add_user_info url evidence claims
    | None -> Error (Bad_answer "no userinfo endpoint")
  in
  of_claims claims

let google_issuer = "https://accounts.google.com"

(* Google documents a second form of the issuer, which some of its tokens have. *)
let google evidence =
  let issuer_of claims =
    match Jwt_text.text "iss" claims with
    | Some "accounts.google.com" as short -> short
    | Some _ | None -> Some google_issuer
  in
  let* claims = claims_of_token ~issuer_of evidence in
  let* identity = of_claims claims in
  Ok { identity with issuer = google_issuer }

let microsoft evidence =
  let issuer_of claims =
    Option.map
      (Printf.sprintf "https://login.microsoftonline.com/%s/v2.0")
      (Jwt_text.text "tid" claims)
  in
  let* claims = claims_of_token ~issuer_of evidence in
  let* identity = of_claims claims in
  (* The administrator of a directory can enter any address. *)
  Ok { identity with email = Option.map (fun email -> { email with verified = false }) identity.email }

(* {1 Only OAuth 2.0} *)

let github_user =
  Schema.(
    obj
      (let+ id = field "id" (int ())
       and+ login = field "login" (string ())
       and+ name = optional "name" (string ())
       and+ picture = optional "avatar_url" (string ()) in
       fun claims ->
         {
           issuer = "https://github.com";
           subject = string_of_int id;
           email = None;
           name = Some (Option.value name ~default:login);
           picture;
           claims;
         }))

(* Whether it is the primary one, and the address. *)
let github_email =
  Schema.(
    obj
      (let+ address = field "email" (string ())
       and+ is_primary = field "primary" bool
       and+ verified = field "verified" bool in
       (is_primary, { address; verified })))

let github { get; get_if_allowed; _ } =
  let user_url = "https://api.github.com/user" in
  (* Unless asked for more, GitHub sends 30, and the primary one can come after them. *)
  let emails_url = user_url ^ "/emails?per_page=100" in
  let* user = get user_url in
  let* identity = read user_url github_user user in
  let* emails = get_if_allowed emails_url in
  match emails with
  | None -> Ok identity
  | Some emails ->
    let* emails = Oauth2_call.read emails_url (Schema.list github_email) emails in
    Ok { identity with email = List.assoc_opt true emails }

let discord_user =
  Schema.(
    obj
      (let+ subject = field "id" (string ~min_length:1 ())
       and+ username = field "username" (string ())
       and+ display_name = optional "global_name" (string ())
       and+ avatar = optional "avatar" (string ())
       and+ address = optional "email" (string ())
       and+ verified = field ~default:false "verified" bool in
       fun claims ->
         {
           issuer = "https://discord.com";
           subject;
           email = Option.map (fun address -> { address; verified }) address;
           name = Some (Option.value display_name ~default:username);
           picture =
             Option.map (Printf.sprintf "https://cdn.discordapp.com/avatars/%s/%s.png" subject) avatar;
           claims;
         }))

let discord { get; _ } =
  let user_url = "https://discord.com/api/users/@me" in
  let* user = get user_url in
  read user_url discord_user user

let custom ~user_url identify { get; _ } =
  let* user = get user_url in
  Result.map_error (Oauth2_call.does_not_fit user_url) (identify user)
