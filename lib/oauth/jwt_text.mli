(** The text of a JSON Web Token, without its signature. For {!Jwt} and
    {!Oauth2}. *)

(** Explained in {!Jwt.type-error}. *)
type error =
  | Malformed
  | Repeated of string
  | Critical of string list
  | No_key
  | Wrong_signature
  | Wrong_type
  | Wrong_issuer
  | Wrong_audience
  | No_expiry
  | Expired
  | Not_yet_valid
  | Wrong_claims of Kirin.Schema.Error.t list

(** [one_line text] is [text] with a space for each control character. A line break that
    somebody has sent could look like the start of another entry in a log. *)
val one_line : string -> string

type members = (string * Yojson.Safe.t) list

type t = {
  header : members;
  payload : string;  (** In base64url, like the next two. *)
  signed : string;  (** What the signature is for. *)
  signature : string;
}

(** Base64url without padding. Only one text stands for the same bytes. *)
val encode : string -> string

val decode : string -> string option

(** The three parts. The header is read, and names nothing that kirin does not
    understand. *)
val parse : string -> (t, error) result

(** Nobody has checked who wrote them. *)
val claims : t -> (members, error) result

(** A name that is there twice. *)
val repeated_name : (string * _) list -> string option

(** [text name members] is the value of [name], if that is a text. *)
val text : string -> members -> string option

(** [check claims] looks at the issuer, the audience and the times. [is_audience] gets the
    members of [aud], which is a text or a list. *)
val check :
  now:float ->
  leeway:int ->
  require_exp:bool ->
  issuer:string ->
  is_audience:(string list -> bool) ->
  members ->
  (unit, error) result
