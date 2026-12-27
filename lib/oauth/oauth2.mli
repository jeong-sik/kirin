(* with type login = { user_id : int } *)
(** Log in with an account at another site: Google, Microsoft, GitHub, Discord, or any
    provider of OpenID Connect or OAuth 2.0.

    It takes two routes. The first one sends the browser to the provider, and to the
    second one, the [redirect_uri], the provider sends it back:

    {[
      open Kirin_auth
      open Kirin_oauth

      let google =
        Oauth2.google
          { id = Sys.getenv "GOOGLE_ID";
            secret = Sys.getenv "GOOGLE_SECRET";
            redirect_uri = "https://app.example.com/login/google/done" }

      let log_in req = Oauth2.start ?return_to:(Kirin.query "next" req) google

      let logged_in ~http req =
        Oauth2.finish ~http google req (function
          | Ok { identity; return_to; tokens = _ } ->
            Kirin.redirect (Option.value return_to ~default:"/")
            |> Session.start logins req { user_id = find_or_add_user identity }
          | Error (Denied | Not_started) -> Kirin.redirect "/login"
          | Error error ->
            Kirin.Logger.error "Login with Google: %s" (Oauth2.error_message error);
            Kirin.problem `Bad_gateway ~detail:"Google does not answer. Please try again later.")

      let routes ~http =
        [ Kirin.get "/login/google" log_in;
          Kirin.get "/login/google/done" (logged_in ~http) ]
    ]}

    {!start} gives the browser a cookie with a random secret, for ten minutes. The
    [state], the [nonce] and the PKCE verifier of the login are made from it. So
    {!finish} accepts the answer to a login that this browser has started, and no
    other one, and a code that somebody has copied from an address is worth nothing.

    @since 3.0.0
    @status stable *)

(** {1 The HTTP client}

    These functions send no requests themselves. They take a function for that, which
    returns the status and the body of the answer, or why there is none.

    It has to check the certificate of the server. The identity of a user is
    trusted because it comes directly from the provider. It also needs a limit for
    the time and for the size of an answer. It should not follow redirects.
    [Kirin_client], in the library [kirin-client], does it like that; the chapter "Login
    with Another Site" of API.md has the function. *)

type request = {
  meth : [ `GET | `POST ];
  url : string;
  headers : (string * string) list;
  body : string;
}

type http = request -> (int * string, string) result

(** {1 Providers} *)

type provider

(** What the provider has given to the application, and the address of the second
    route, exactly as it is registered there. If that starts with [http://], as in
    development, the cookie of the login is not [Secure]. *)
type client = { id : string; secret : string; redirect_uri : string }

(** The [issuer] of an identity is always [https://accounts.google.com], also when Google
    has written [accounts.google.com] into the token. *)
val google : client -> provider

(** [microsoft ~tenant client]: [tenant] is the id of a directory, or ["common"] for
    everybody who has any account of Microsoft. The claim [tid] says to which
    directory a user belongs. Microsoft does not say whether an address is verified,
    so it never is one here. *)
val microsoft : tenant:string -> client -> provider

(** A GitHub App may not read the address of a user, unless it has the permission "Email
    addresses" for users (read-only). Without it, [email] is [None]. For an OAuth App, kirin
    asks the user for the address. *)
val github : client -> provider
val discord : client -> provider

(** [openid ~name ~issuer ~authorize_url ~token_url client] is another provider of
    OpenID Connect. It publishes these values as [issuer], [authorization_endpoint] and
    [token_endpoint] at [<issuer>/.well-known/openid-configuration]. [name] is a word of
    your own for the cookie.

    - [userinfo_url] is the [userinfo_endpoint] there. Many providers put only the
      [sub] of a user into the token, and the name and the address there.
    - [scopes] are what the login asks for: [openid], [email] and [profile], unless
      given. Without [openid] it is no login with OpenID Connect.
    - [trusted_audiences] are others that the [id_token] may be for as well. A token that
      also names somebody else is refused, as the standard asks. That of ZITADEL, for
      example, names all clients of a project, and the project.
    - [secret_in] is where the token endpoint wants the secret: in the header, which is
      the default ([client_secret_basic]), or in the body ([client_secret_post]).

    Kakao, for example, has [account_email] for the address, and refuses a login that asks
    for something that is not set up for the application:

    {[
      let kakao =
        Oauth2.openid ~name:"kakao" ~issuer:"https://kauth.kakao.com"
          ~authorize_url:"https://kauth.kakao.com/oauth/authorize"
          ~token_url:"https://kauth.kakao.com/oauth/token"
          ~userinfo_url:"https://kapi.kakao.com/v1/oidc/userinfo"
          ~scopes:[ "openid"; "account_email" ] ~secret_in:`Body
          { id = Sys.getenv "KAKAO_ID";
            secret = Sys.getenv "KAKAO_SECRET";
            redirect_uri = "https://app.example.com/login/kakao/done" }
    ]}

    {b A login with Apple that asks for a name or an address does not work.} For these,
    Apple wants [response_mode=form_post]: its page sends the browser back with a form.
    That is a POST from another site, so the cookie of the login does not come with it.

    @raise Invalid_argument if [scopes] is without [openid]. *)
val openid :
  name:string ->
  issuer:string ->
  authorize_url:string ->
  token_url:string ->
  ?userinfo_url:string ->
  ?scopes:string list ->
  ?trusted_audiences:string list ->
  ?secret_in:[ `Header | `Body ] ->
  client ->
  provider

(** Who has logged in. *)
type identity = {
  issuer : string;
  subject : string;
      (** Together with [issuer] it names the account, and never another one. Store
          both with your user, and find the user by them. *)
  email : email option;  (** An address can change, and get another owner. *)
  name : string option;
  picture : string option;  (** An address of an image. *)
  claims : Yojson.Safe.t;  (** Everything that the provider says about the user. *)
}

(** [verified] is [true] if the provider says that the address belongs to the user.
    If it is not, anybody can have entered it. *)
and email = { address : string; verified : bool }

(** [custom ~name ~authorize_url ~token_url ~scopes ~user_url identify client] is a
    provider with OAuth 2.0 alone, which has no standard for who the user is. After
    the login kirin asks [user_url] with the access token, and [identify] reads the
    answer. *)
val custom :
  name:string ->
  authorize_url:string ->
  token_url:string ->
  scopes:string list ->
  user_url:string ->
  ?secret_in:[ `Header | `Body ] ->
  (Yojson.Safe.t -> (identity, Kirin.Schema.Error.t list) result) ->
  client ->
  provider

(** {1 The login} *)

(** [start provider] sends the browser to the provider.

    - [return_to] is the page to show after the login. One that is not
      {!Kirin.Response.is_local}, or is longer than 2048 bytes, is forgotten.
    - [scopes] are asked for in addition to those that the login needs.
    - [parameters] are for what one provider has beyond the standard. Google sends a
      refresh token for [("access_type", "offline")].

    One browser can have one login at a time with a provider. The last one counts.

    @raise Invalid_argument if a name in [parameters] is there twice, or is one of
    those that kirin sends. *)
val start :
  ?return_to:string ->
  ?scopes:string list ->
  ?parameters:(string * string) list ->
  provider ->
  Kirin.Response.t

type tokens = {
  access_token : string;  (** For requests to the provider in the name of the user. *)
  refresh_token : string option;
  expires_in : int option;  (** Seconds from now, for the access token. *)
  scope : string option;  (** What the user has allowed, if it is not all of it. *)
}

type login = {
  identity : identity;
  tokens : tokens;
  return_to : string option;  (** From {!start}. It is a path of this site. *)
}

type error =
  | Denied  (** The user did not agree. *)
  | Not_started
      (** This browser has not started this login. It took more than ten minutes, for
          example, or another one was started after it. *)
  | Refused of { code : string; description : string option }
      (** Another error of the provider, with a code of RFC 6749 (4.1.2.1 and 5.2):
          ["invalid_client"] for a wrong secret, or ["invalid_grant"] if a refresh
          token is not valid any more. *)
  | Unreachable of string  (** What the HTTP client said. *)
  | Bad_answer of string  (** The provider did not say what the standard asks for. *)
  | Bad_id_token of Jwt.error

(** One line for a log. It contains no token. *)
val error_message : error -> string

(** [finish ~http provider req respond] is for the route of the [redirect_uri]. It gets
    the tokens and finds out who the user is, and answers with [respond result].

    With OpenID Connect it checks the issuer, the audience, the times and the [nonce]
    of the [id_token], that it was issued to this client if it says to whom, and that the
    answer of the [userinfo_url] is about the same user. It does not check the signature,
    because the token comes directly from the provider (OpenID Connect Core, 3.1.3.7).

    Every result but [Not_started] ends the login, also when [respond] raises: the
    browser forgets the cookie. No cache stores the response.

    [clock] tells the time. The default is {!Kirin.Time_compat}, which the server
    sets. *)
val finish :
  ?clock:_ Eio.Time.clock ->
  http:http ->
  provider ->
  Kirin.Request.t ->
  ((login, error) result -> Kirin.Response.t) ->
  Kirin.Response.t

(** [refresh ~http provider refresh_token] is new tokens for the user, without the
    browser. Store the [refresh_token] of the result: the one of before may be worth
    nothing now. So do this once at a time for each user. *)
val refresh : http:http -> provider -> string -> (tokens, error) result
