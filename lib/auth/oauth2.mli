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
val login_handler :
  provider -> ?scope:string list -> ?secure:bool -> unit -> 'a -> Kirin.Response.t
(** [login_handler provider ?scope ?secure ()] returns the handler.
    [secure] defaults to [true]: the [oauth_state] cookie is the sole
    CSRF guard for the callback, so it must never travel cleartext.
    Local-dev callers on plain HTTP can opt out with [~secure:false]. *)

val verify_state : Kirin.Request.t -> string -> bool
(** Compares the [oauth_state] cookie with the [state] value returned by
    the OAuth provider using [Eqaf.equal], whose running time does not
    depend on where two equal-length values differ. This removes the
    prefix-leak timing oracle that OCaml's [=] would expose on every
    callback. Returns [false] when the cookie is missing. *)
