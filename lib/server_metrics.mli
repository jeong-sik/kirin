(** What a server counts about itself, see {!Metrics.server}. *)

type t

(** The numbers of all servers on the same metrics go into the same series. *)
val create : Metrics.t -> t

val finished : t -> Finished.t -> unit

(** Counts what [fn] does as a request, a connection of an upgraded protocol, an event
    stream or work in the background, for as long as it runs. *)

val during_request : t -> (unit -> 'a) -> 'a
val during_upgrade : t -> (unit -> 'a) -> 'a
val during_events : t -> (unit -> 'a) -> 'a
val during_background : t -> (unit -> 'a) -> 'a

(** [while_open t ~max_connections ~load fn] is around the whole life of a server. *)
val while_open : t -> max_connections:int -> load:Kirin_http.Load.t -> (unit -> 'a) -> 'a

(** For a request that the server did not take on. *)
val refused : t -> Kirin_http.Load.full -> unit

val on_event : t -> Kirin_http.Listener.event -> unit
