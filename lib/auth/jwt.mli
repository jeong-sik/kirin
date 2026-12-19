type algorithm = HS256 | HS384 | HS512
type header = { alg : algorithm; typ : string; }
type claims = {
  iss : string option;
  sub : string option;
  aud : string option;
  exp : float option;
  nbf : float option;
  iat : float option;
  jti : string option;
}
type t = { header : header; claims : claims; payload : Yojson.Safe.t; }
val algorithm_to_string : algorithm -> string
val algorithm_of_string : string -> algorithm option
val base64url_encode : string -> string
val base64url_decode : string -> (string, [> `Msg of string ]) result
val sign : algorithm:algorithm -> secret:string -> String.t -> string
val header_to_json :
  header -> [> `Assoc of (string * [> `String of string ]) list ]
val encode :
  ?algorithm:algorithm ->
  secret:string ->
  payload:Yojson.Safe.t ->
  ?iss:string ->
  ?sub:string ->
  ?aud:string -> ?exp:float -> ?nbf:float -> ?jti:string -> unit -> string

(** Extract claims from JSON without validating them. A non-number
    [exp] / [nbf] / [iat] reads as [None]. [decode] and [decode_unsafe]
    do not use this function; they return an [Error] for any
    wrong-typed claim.
    @raise Yojson.Safe.Util.Type_error if [json] is not an object, or if
    [iss] / [sub] / [aud] / [jti] is neither a string nor [null]. *)
val claims_of_json : Yojson__Safe.t -> claims

(** Decode and verify a token. Never raises on malformed input.

    Returns [Error] when the token is malformed, the signature does not
    match, a standard claim has the wrong JSON type
    (["Invalid claim: <name>"]), the token has expired ([exp <= now]) or
    it is not yet valid ([nbf > now]).

    String claims ([iss], [sub], [aud], [jti]) must be a string, [null]
    or absent. Numeric claims ([exp], [nbf], [iat]) must be a finite
    number, [null] or absent. An array [aud] is rejected, because
    [claims.aud] holds a single string. The payload must be a JSON
    object.

    @param now current time in seconds since the epoch; defaults to
    [Unix.gettimeofday ()]. *)
val decode : ?now:float -> secret:string -> string -> (t, string) result

(** Parse a token without verifying the signature, [exp] or [nbf].
    Header, payload and claim errors are the same as [decode]'s. *)
val decode_unsafe : string -> (t, string) result
val get_claim : t -> string -> Yojson__Safe.t

(** [true] when [exp <= Unix.gettimeofday ()], the same rule [decode]
    uses. A token without [exp] never expires. *)
val is_expired : t -> bool
val subject : t -> string option
val time_to_expiry : t -> float option
