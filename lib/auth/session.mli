type data = (string, string) Hashtbl.t
type entry = {
  data : data;
  created_at : float;
  mutable last_accessed : float;
  mutable expires_at : float option;
}
type store = {
  get : string -> entry option;
  set : string -> entry -> unit;
  delete : string -> unit;
  cleanup : unit -> unit;
}
val bytes_to_hex : string -> string
val generate_id : unit -> string

val default_cookie : Kirin.Cookie.t
(** The cookie that holds the session id unless [?cookie] names another:
    [__Host-kirin_session], with [SameSite=Strict] and the other defaults of
    {!Kirin.Cookie.make}. Because its name starts with [__Host-], no other
    subdomain can plant a session in a browser.

    Browsers take it over HTTPS only. Development over plain HTTP needs a cookie
    of another name, declared with [~secure:false]. An app that passes [?cookie]
    to one of the functions below, or to {!Auth_middleware.session}, passes the
    same cookie to all of them. *)

val create_memory_store : ?max_age:float -> unit -> store
val create : store -> ?expires_in:float -> unit -> string
val get_entry : store -> string -> entry option
val set : store -> string -> string -> string -> bool
val get : store -> string -> string -> string option
val get_all : store -> string -> (string * string) list
val remove : store -> string -> string -> bool
val destroy : store -> string -> unit
val regenerate : store -> string -> string option
val get_id_from_request :
  ?cookie:Kirin.Cookie.t -> Kirin.Request.t -> string option
val set_session_cookie :
  ?cookie:Kirin.Cookie.t -> string -> Kirin.Response.t -> Kirin.Response.t
val clear_session_cookie :
  ?cookie:Kirin.Cookie.t -> Kirin.Response.t -> Kirin.Response.t
val middleware :
  ?cookie:Kirin.Cookie.t ->
  ?create_if_missing:bool ->
  store ->
  (Kirin.Request.t -> Kirin.Response.t) ->
  Kirin.Request.t -> Kirin.Response.t
val get_id : ?cookie:Kirin.Cookie.t -> Kirin.Request.t -> string option
