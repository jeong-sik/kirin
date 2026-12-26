(** Who has logged in, for {!Oauth2}. *)

open Oauth2_type

(** What there is to find it out. *)
type evidence = {
  now : float;
  client_id : string;
  nonce : string;  (** What the id_token has to repeat. *)
  id_token : string option;
  get : string -> (Yojson.Safe.t, error) result;
      (** The JSON at an address, with the access token of the login. *)
}

type finder = evidence -> (identity, error) result

(** The claims of the id_token, and those that [userinfo_url] adds. *)
val openid : issuer:string -> userinfo_url:string option -> finder

(** An id_token of any directory, whose issuer has the id of the directory in it. *)
val microsoft : finder

val github : finder
val discord : finder

(** [custom ~user_url identify] reads the answer of [user_url]. *)
val custom :
  user_url:string -> (Yojson.Safe.t -> (identity, Kirin.Schema.Error.t list) result) -> finder
