(** See {!Kirin_testing.Websocket}. *)

type t

type message = Kirin.Websocket.message =
  | Text of string
  | Binary of string

exception Refused of string Kirin_client.response

val connect :
  ?visitor:Kirin_client.t ->
  ?headers:(string * string) list ->
  ?protocols:string list ->
  Hosts.t ->
  string ->
  t

val protocol : t -> string option
val send : t -> message -> unit
val receive : t -> message option
val close : ?code:int -> ?reason:string -> t -> unit
val closed : t -> int * string
val vanish : t -> unit
