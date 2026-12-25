(** OAuth2 Authorization Code flow: the requests to a provider and the reading
    of its answers. The app sends the token request with its own HTTP client.
    Here that is [post url body], which returns the JSON of the answer:

    {[
      let google =
        Oauth2.Provider.google ~client_id ~client_secret
          ~redirect_uri:"https://app.example.com/auth/callback"

      let login = Oauth2.login_handler google ()

      let callback req =
        match Kirin.query_opt "state" req, Kirin.query_opt "code" req with
        | None, _ | _, None -> Kirin.redirect "/login"
        | Some state, Some code ->
          Oauth2.verify_state req state (function
            | Error (`Missing | `Mismatch) -> Kirin.redirect "/login"
            | Ok () ->
              post google.token_url (Oauth2.token_request_body google code)
              |> Oauth2.try_parse_tokens
              |> log_in)
    ]} *)

type provider = {
  name : string;
  client_id : string;
  client_secret : string;
  authorize_url : string;
  token_url : string;
  userinfo_url : string option;
  redirect_uri : string;
  scopes : string list;
}
type tokens = {
  access_token : string;
  token_type : string;
  expires_in : int option;
  refresh_token : string option;
  scope : string option;
  id_token : string option;
}
type user_info = {
  id : string;
  email : string option;
  name : string option;
  picture : string option;
  raw : Yojson.Safe.t;
}
module Provider :
  sig
    val create :
      name:string ->
      client_id:string ->
      client_secret:string ->
      authorize_url:string ->
      token_url:string ->
      ?userinfo_url:string ->
      redirect_uri:string -> ?scopes:string list -> unit -> provider
    val google :
      client_id:string ->
      client_secret:string -> redirect_uri:string -> provider
    val github :
      client_id:string ->
      client_secret:string -> redirect_uri:string -> provider
    val discord :
      client_id:string ->
      client_secret:string -> redirect_uri:string -> provider
    val microsoft :
      client_id:string ->
      client_secret:string ->
      redirect_uri:string -> ?tenant:string -> unit -> provider
  end
val generate_state : unit -> string
val authorization_url :
  ?scope:string list ->
  ?state:string ->
  ?extra_params:(string * string) list -> provider -> string * string
val parse_tokens : Yojson__Safe.t -> tokens
(** @raise Yojson.Safe.Util.Type_error when
    - the JSON is not an object;
    - [access_token] is missing, [null] or not a string (this includes an
      RFC 6749 §5.2 error response);
    - [expires_in] is neither an OCaml [int] nor [null] (a string such as
      ["3600"], a float such as [3600.0] or an integer too large for
      [int]);
    - [token_type], [refresh_token], [scope] or [id_token] is neither a
      string nor [null]. *)

val try_parse_tokens : Yojson__Safe.t -> (tokens, string) result
(** Result-returning variant. Use in any path where the provider response
    is not statically guaranteed to be well-formed.

    An RFC 6749 §5.2 error response (an object with a string [error])
    returns [Error "OAuth2 error response: <error>"], followed by
    [": <error_description>"] when the provider sent one. The description
    is provider-supplied text. Every case where [parse_tokens] raises
    returns [Error] with the [Type_error] message. *)

val exchange_code_params : provider -> string -> (string * string) list
val token_request_body : provider -> string -> string
val refresh_token_params : provider -> string -> (string * string) list

val parse_user_info : provider -> Yojson__Safe.t -> user_info
(** Fields read depend on [provider.name]: ["github"] reads [id],
    [email], [name], [avatar_url]; ["discord"] reads [id], [email],
    [username], [avatar]; ["microsoft"] reads [id], [mail],
    [displayName]; ["google"] and any other name read [id], [email],
    [name], [picture].
    @raise Yojson.Safe.Util.Type_error when
    - the JSON is not an object;
    - [id] is missing, [null] or of the wrong type: for ["github"] it
      must be an OCaml [int] (a string id raises), for every other
      provider a string;
    - any other field read for that provider is neither a string nor
      [null]. *)

val try_parse_user_info : provider -> Yojson__Safe.t -> (user_info, string) result
(** Result-returning variant. Every case where [parse_user_info] raises
    returns [Error] with the [Type_error] message. *)

val generate_code_verifier : unit -> string
val generate_code_challenge : String.t -> string
val authorization_url_pkce :
  ?scope:string list ->
  ?state:string ->
  ?extra_params:(string * string) list ->
  provider -> string * string * string
val exchange_code_params_pkce :
  provider -> string -> string -> (string * string) list
val state_cookie : Kirin.Cookie.t
(** The cookie that holds the state between {!login_handler} and
    {!verify_state} unless [?state_cookie] names another:
    [__Host-oauth_state], kept for 10 minutes. Browsers take it over HTTPS
    only. Development over plain HTTP needs a cookie of another name, declared
    with [~secure:false] and passed to both functions. *)

val login_handler :
  provider ->
  ?scope:string list ->
  ?state_cookie:Kirin.Cookie.t ->
  unit ->
  Kirin.Request.t ->
  Kirin.Response.t
(** [login_handler provider ()] is a handler that sends the user to the
    provider. It puts a new state into the address and into the cookie. The
    cookie is what ties the callback to the browser that started the login. *)

val verify_state :
  ?state_cookie:Kirin.Cookie.t ->
  Kirin.Request.t ->
  string ->
  ((unit, [ `Missing | `Mismatch ]) result -> Kirin.Response.t) ->
  Kirin.Response.t
(** [verify_state req state respond] compares [state], which the provider sent
    back, with the state cookie of [req], and is the response that [respond]
    gives for the outcome.
    - [Ok ()]: this browser started the login. The response also removes the
      cookie, so the browser cannot use the same state again. With a
      [state_cookie] whose name does not start with [__Host-], another
      subdomain could have planted the state of its own login.
    - [Error `Missing]: there is no state cookie. The login is finished
      already, took longer than the cookie lives, or began in another browser.
    - [Error `Mismatch]: the callback belongs to another login. The cookie
      stays, so that a forged callback does not cancel a login in progress.

    What [respond] raises passes through, and the cookie then stays. How long
    the comparison takes does not tell where the two values differ. *)
