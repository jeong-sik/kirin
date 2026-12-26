(** Requests to a provider, for {!Oauth2}. *)

open Oauth2_type

(** Where the token endpoint wants the secret of the client. *)
type secret_in = [ `Header | `Body ]

(** [get_tokens http ~url client secret_in parameters] is what the token endpoint [url]
    answers, with the [id_token] if there is one. *)
val get_tokens :
  http ->
  url:string ->
  client ->
  secret_in ->
  (string * string) list ->
  (tokens * string option, error) result

(** [get http ~access_token url] is the JSON at [url]. *)
val get : http -> access_token:string -> string -> (Yojson.Safe.t, error) result

(** As {!get}, but [None] if the answer is 403 or 404: this token is not for this. *)
val get_if_allowed :
  http -> access_token:string -> string -> (Yojson.Safe.t option, error) result

(** [read url schema json] is what [schema] makes of [json], the answer of [url]. *)
val read : string -> 'a Kirin.Schema.t -> Yojson.Safe.t -> ('a, error) result

(** The error of {!read}. *)
val does_not_fit : string -> Kirin.Schema.Error.t list -> error

(** A member that is not there, or is [null]. *)
val optional : string -> 'a Kirin.Schema.t -> 'a option Kirin.Schema.fields
