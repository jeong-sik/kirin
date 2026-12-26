(** What a server tells about its work, to whoever wants to know. *)

module Application = Kirin_http.Application

type t

(** [on_finished] gets every request that is over. *)
val create : on_finished:(Finished.t -> unit) -> t

(** [for_request t ~respond ~on_failure] is for {!Connection.share}. It knows of each
    request what the others find out about it, see {!Exchange}, and puts the id into the
    response. *)
val for_request :
  t ->
  respond:(Exchange.t -> Application.request -> Kirin_http.Response.t) ->
  on_failure:(Kirin_http.Head.t option -> Application.failure -> Kirin_http.Response.t) ->
  peer:Eio.Net.Sockaddr.stream ->
  (Application.t -> unit) ->
  unit

(** For {!Kirin_http.Listener.run}. *)
val on_event : t -> Kirin_http.Listener.event -> unit
