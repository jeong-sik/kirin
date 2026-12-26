(** What a server tells about its work, to whoever wants to know. *)

module Connection = Kirin_http.Connection

type t

(** One is for a whole server, with all its domains. [on_finished] gets every request that
    is over, [metrics] what {!Server_metrics} counts, and [tracer] a span for each
    request. *)
val create :
  on_finished:(Finished.t -> unit) -> metrics:Metrics.t option -> tracer:Trace.t option -> t

(** [while_open t ~max_connections fn] is around the whole life of the server. *)
val while_open : t -> max_connections:int -> (unit -> 'a) -> 'a

(** [for_request t ~clock ~respond ~on_failure] is for {!Connection.share}. It knows of
    each request what the others find out about it, see {!Exchange}, and puts the id into
    the response. *)
val for_request :
  t ->
  clock:Span.clock ->
  respond:(Exchange.t -> Connection.request -> Kirin_http.Response.t) ->
  on_failure:(Kirin_http.Head.t option -> Connection.failure -> Kirin_http.Response.t) ->
  peer:Eio.Net.Sockaddr.stream ->
  (Connection.application -> unit) ->
  unit

(** For {!Kirin_http.Listener.run}. *)
val on_event : t -> Kirin_http.Listener.event -> unit

(** Around the work of {!Request.background}. *)
val during_background : t -> (unit -> 'a) -> 'a
