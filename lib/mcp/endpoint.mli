(** A server over HTTP: the transport that the protocol calls Streamable HTTP. *)

val routes :
  ?path:string ->
  ?origins:Origins.t ->
  ?on_finished:('p Watch.finished -> unit) ->
  access:'p Access.t ->
  'p Server.t ->
  Kirin.Router.route list
