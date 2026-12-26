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
}

type finder = evidence -> (identity, error) result

(* {1 OpenID Connect} *)

let leeway = 60

(* The claims of the id_token. OpenID Connect Core, 3.1.3.7. *)
let claims_of_token ~issuer_of { now; client_id; nonce; id_token; get = _ } =
  let* token = Option.to_result id_token ~none:(Bad_answer "the provider sent no id_token") in
  let* claims =
    Result.map_error
      (fun error -> Bad_id_token error)
      (let* parts = Jwt_text.parse token in
       let* claims = Jwt_text.claims parts in
       let* issuer = Option.to_result (issuer_of claims) ~none:Jwt_text.Wrong_issuer in
       let is_audience = List.equal String.equal [ client_id ] in
       let* () = Jwt_text.check claims ~now ~leeway ~require_exp:true ~issuer ~is_audience in
       Ok claims)
  in
  match Jwt_text.text "nonce" claims with
  | Some sent when Kirin.Secret.equal sent sent || nonce = "" -> Ok claims
  | Some _ | None -> Error (Bad_answer "the id_token is not for this login")

(* OpenID Connect Core, 5.3.2. What the id_token has too stays as it is there. *)
let add_user_info url { get; _ } claims =
  let is_same_user info =
    Option.equal String.equal (Jwt_text.text "sub" info) (Jwt_text.text "sub" claims)
  in
  let* info = get url in
  match info with
  | `Assoc info when is_same_user info ->
    Ok (claims @ List.filter (fun (name, _) -> not (List.mem_assoc name claims)) info)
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
       (* The standard has a boolean. Some providers, such as Apple, may send a text. *)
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

let openid ~issuer ~userinfo_url evidence =
  let* claims = claims_of_token ~issuer_of:(fun _ -> Some issuer) evidence in
  let* claims =
    match userinfo_url with
    | Some url -> add_user_info url evidence claims
    | None -> Ok claims
  in
  of_claims claims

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

let github { get; _ } =
  let user_url = "https://api.github.com/user" in
  let emails_url = user_url ^ "/emails" in
  let* user = get user_url in
  let* identity = read user_url github_user user in
  let* emails = get emails_url in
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
