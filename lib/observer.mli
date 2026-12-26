(** What a server tells about its work, to whoever wants to know. *)

module Connection = Kirin_http.Connection

type t

(** [on_finished] gets every request that is over. *)
val create : on_finished:(Finished.t -> unit) -> t

(** [for_request t ~respond ~on_failure] is for {!Connection.share}. It knows of each
    request what the others find out about it, see {!Exchange}, and puts the id into the
    response. *)
val for_request :
  t ->
  respond:(Exchange.t -> Connection.request -> Kirin_http.Response.t) ->
  on_failure:(Kirin_http.Head.t option -> Connection.failure -> Kirin_http.Response.t) ->
  peer:Eio.Net.Sockaddr.stream ->
  (Connection.application -> unit) ->
  unit

(** For {!Kirin_http.Listener.run}. *)
val on_event : t -> Kirin_http.Listener.event -> unit
