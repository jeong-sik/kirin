(** JSON Web Tokens: claims that one program signs and another one can rely on
    (RFC 7519).

    {[
      open Kirin_auth
      open Kirin_oauth

      let key = Jwt.hs256 (Sys.getenv "JWT_KEY")
      let issuer = "https://example.com" and audience = "https://api.example.com"

      let token_for user_id =
        Jwt.sign key ~issuer ~audience ~valid_for:3600 [ ("sub", `String user_id) ]

      type caller = { user_id : string; admin : bool }

      let caller =
        Kirin.Schema.(
          obj
            (let+ user_id = field "sub" (string ~min_length:1 ())
             and+ admin = field ~default:false "admin" bool in
             { user_id; admin }))

      let check =
        Auth.bearer (fun token ->
          Jwt.verify [ key ] ~issuer ~audience caller token
          |> Result.map_error (fun error ->
               Kirin.Logger.info "A token was refused: %s" (Jwt.error_message error);
               Auth.Unknown))
    ]}

    The client learns only that its token is not valid, so the log is the place where
    you see why.

    A token is not encrypted: whoever has it can read it. It is valid until its
    time is over, also after its user has logged out or is locked out. For pages in
    a browser use [Kirin_auth.Session], which has neither problem. For a value in a link use
    {!Kirin.Signed}.

    @since 3.0.0
    @status stable *)

(** {1 Keys}

    A key belongs to one algorithm. A token whose header names another one does not
    get to it. *)

type 'use key

(** A [shared key] signs and verifies: every program that can verify with it could
    sign as well. *)
type shared

(** A [public key] only verifies. *)
type public

(** [hs256 secret] is a key for HMAC with SHA-256. [secret] is random:
    [openssl rand -hex 32] prints one. [id] goes into the tokens as [kid].

    To replace a key without an interruption, give both an [id], verify with
    both, and drop the old one when the tokens that it signed have expired.

    @raise Invalid_argument if [secret] is shorter than 32 bytes, the output of the
    hash (RFC 7518, 3.2). *)
val hs256 : ?id:string -> string -> shared key

(** The same with SHA-384, from 48 bytes on. *)
val hs384 : ?id:string -> string -> shared key

(** The same with SHA-512, from 64 bytes on. *)
val hs512 : ?id:string -> string -> shared key

(** [jwks text] is the keys of a JSON Web Key Set (RFC 7517), as a login server
    publishes it at its [jwks_uri]: the RSA keys, for RS256, and those of the curve
    P-256, for ES256. As the standard asks, keys of other kinds are left out, and so
    are RSA keys with less than 2048 bits.

    A login server replaces its keys from time to time. So load the set again, for
    example every hour. *)
val jwks : string -> (public key list, [ `Not_a_key_set ]) result

(** {1 Signing} *)

(** [sign key ~issuer ~audience ~valid_for claims] is a token with [claims] and
    [iss], [aud], [iat] and [exp], which is [valid_for] seconds from now. [typ] goes
    into the header, and is ["JWT"] unless given.

    [clock] tells the time. The default is {!Kirin.Time_compat}, which the server
    sets.

    @raise Invalid_argument if [valid_for] is not positive, if [claims] has one of
    these four claims, or has a name twice, or if {!verify} could not read the token:
    with a text that is not UTF-8, [nan], or more than 128 lists and objects inside each
    other. *)
val sign :
  ?clock:_ Eio.Time.clock ->
  ?typ:string ->
  shared key ->
  issuer:string ->
  audience:string ->
  valid_for:int ->
  (string * Yojson.Safe.t) list ->
  string

(** {1 Verifying} *)

(** Why a token is not accepted. *)
type error = Jwt_text.error =
  | Malformed  (** Not three parts of base64url, with a JSON object in the first two. *)
  | Repeated of string
      (** The header or the claims have this name twice, and two programs could read
          two different values. *)
  | Critical of string list
      (** The header says in [crit] that one has to understand these extensions to
          read the token. Kirin knows none. *)
  | No_key
      (** No key has the algorithm that the token names, and its [kid] if it has
          one. That is also the answer to the algorithm [none]. *)
  | Wrong_signature
  | Wrong_type  (** Another [typ] than the one asked for. *)
  | Wrong_issuer
  | Wrong_audience
  | No_expiry
  | Expired
  | Not_yet_valid
  | Wrong_claims of Kirin.Schema.Error.t list  (** What the schema says. *)

(** One line for a log. *)
val error_message : error -> string

(** [verify keys ~issuer ~audience schema token] is what [schema] makes of the
    claims, if one of [keys] has signed the token, [iss] is [issuer], [aud] is
    [audience] or a list with it, and the token is valid now.

    A token without [exp] is refused, unless [~require_exp:false] is given.
    [leeway] is how many seconds the clock of the issuer may be off, 60 unless
    given. With [typ], the header has to have this type, such as ["at+jwt"] for an
    access token of RFC 9068. That keeps apart two kinds of tokens that the same
    issuer makes for the same audience. *)
val verify :
  ?clock:_ Eio.Time.clock ->
  ?leeway:int ->
  ?require_exp:bool ->
  ?typ:string ->
  _ key list ->
  issuer:string ->
  audience:string ->
  'a Kirin.Schema.t ->
  string ->
  ('a, error) result
