(* with
   module Score : sig type t val to_json : t -> string val list_to_json : t list -> string end
   module Store : sig val scores : unit -> Score.t list end *)
(** Server-sent events (HTML standard, section 9.2): a response that stays open,
    and a browser that reads events from it as they come.

    {v
const events = new EventSource("/scores")
events.addEventListener("score", e => show(JSON.parse(e.data)))
    v}

    When the response ends or the connection breaks, the browser asks again
    after a few seconds, and says which event it has got last.

    {!stream} is for a response with an end, such as the progress of a job.
    {!follow} is for what goes on and on: it passes on what is published in a
    {!Hub}. *)

(** {1 Events} *)

(** Build one with the functions below: they refuse what cannot be written, so
    every event can be sent. *)
type event = private {
  event : string option;
  data : string;
  id : string option;
  retry : int option;
}

(** [data d] arrives as a ["message"] event. *)
val data : string -> event

(** [event name d] arrives at the listeners for [name].
    @raise Invalid_argument if [name] contains CR or LF. *)
val event : string -> string -> event

(** [with_id id e]: the browser sends the last [id] it has got when it comes
    back, see {!last_event_id}.
    @raise Invalid_argument if [id] contains CR, LF or NUL. *)
val with_id : string -> event -> event

(** [with_retry ms e]: from now on the browser waits so many milliseconds before
    it asks again.
    @raise Invalid_argument if [ms] is negative. *)
val with_retry : int -> event -> event

(** [encode e] is [e] as it is sent. [data] becomes one [data:] line for each of
    its lines, which end with CR, LF or both; the browser joins them with LF. *)
val encode : event -> string

(** {1 Responses} *)

(** [stream write] is a response for the events that [write send] sends. It
    ends when [write] returns. [write] is cancelled when the client leaves;
    what {!Response.type-body} says about streams applies here too.

    A server that stops waits for [write] as long as for a request, see
    {!Server.config}. One that goes on for ever has to look at
    {!Request.stopping}, or every stop takes that long.

    When nothing was sent for [heartbeat] seconds (default: 15), a line goes out
    that browsers ignore: proxies close connections that are quiet, and without
    a try nobody finds out that a client is gone. [infinity] turns this off.
    @raise Invalid_argument if [heartbeat] is not positive. *)
val stream : ?heartbeat:float -> ((event -> unit) -> unit) -> Response.t

(** [follow hub req ~snapshot ~event] sends what is published in [hub].

    {[
      let scores : Score.t Hub.t = Hub.create ()

      let live req =
        Sse.follow scores req
          ~snapshot:(fun () -> [ Sse.event "all" (Score.list_to_json (Store.scores ())) ])
          ~event:(fun score -> Some (Sse.event "score" (Score.to_json score)))
    ]}

    A new client gets the events of [snapshot ()], which say how things are, and
    then [event message] for each message from then on. [None] is for a message
    that this client does not get.

    A client that comes back goes on where it was. If the hub no longer has
    everything since then, or if the client is too slow for it, the client gets
    [snapshot ()] again. So there are two rules for a page: a snapshot replaces
    what it has, and an event changes it.

    [snapshot] runs after the subscription has begun, so no change is lost in
    between, and the first events may already be part of it. Change the state
    first and publish then, never the other way round.

    The response ends when the hub is closed, and the browser is told not to ask
    again (204) once it has got everything. When the server stops, the response
    ends as well, and the browser comes back.

    The ids of the events are positions in the hub, see {!Hub.position}; one
    that [event] sets is replaced. [recent] is for {!Hub.subscribe}, whenever a
    client gets a snapshot, and [heartbeat] is the same as for {!stream}. *)
val follow :
  ?heartbeat:float ->
  ?recent:int ->
  snapshot:(unit -> event list) ->
  event:('a -> event option) ->
  'a Hub.t ->
  Request.t ->
  Response.t

(** The id that the client has got last, when it comes back. {!follow} looks at
    it itself. *)
val last_event_id : Request.t -> string option
