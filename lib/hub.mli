(** Passing messages on to everybody who follows.

    A hub keeps the last messages in one place, and a subscription is no more
    than a position in there. So {!publish} never waits for anybody, a
    subscriber that leaves has nothing to give back, and one that is too slow,
    or comes back too late, is told that it has missed something.

    {[
      let room : string Hub.t = Hub.create ()

      let chat req =
        Websocket.upgrade req (fun ws ->
          let messages = Hub.subscribe room in
          let rec pass_on () =
            match Hub.next messages with
            | Message text -> Websocket.send ws (Text text); pass_on ()
            | Missed _ -> Websocket.close ~code:1008 ~reason:"too slow" ws
            | Closed -> ()
          in
          Eio.Fiber.first pass_on (fun () ->
            Websocket.iter
              (function Text text -> Hub.publish room text | Binary _ -> ())
              ws))
    ]}

    A hub can be used from every domain. It reaches the subscribers of one
    process: with several, each has its own. For browsers that only listen
    there is {!Sse.follow}. *)

type 'a t

(** [create ()] is a hub that keeps the last [keep] messages (default: 1000).
    That is how far a subscriber can be behind without missing one, and how
    many messages stay in memory.
    @raise Invalid_argument if [keep] is less than 1. *)
val create : ?keep:int -> unit -> 'a t

(** [publish t message] is for everybody who is subscribed now. All of them see
    the messages in the same order. After {!close} nobody gets it. *)
val publish : 'a t -> 'a -> unit

(** [close t] is the end: subscribers get what was published before, and then
    {!Closed}. *)
val close : 'a t -> unit

(** One subscriber's place in the messages. When several fibers take from the
    same subscription, each message goes to one of them. *)
type 'a subscription

(** [subscribe t] gets what is published from now on, and before that the last
    [recent] messages, as far as the hub still has them (default: 0, and less
    than that is none too).

    To start from a state that the messages change, subscribe first and read
    the state after that: then no change is lost in between. The first messages
    may already be part of the state. *)
val subscribe : ?recent:int -> 'a t -> 'a subscription

type 'a news =
  | Message of 'a
  | Missed of int
      (** So many messages are gone that this subscriber has not seen. What
          follows are the ones that the hub still has. *)
  | Closed

(** [next s] waits for something new. It never waits again after {!Closed}. *)
val next : 'a subscription -> 'a news

(** [poll s] is [None] when there is nothing new. *)
val poll : 'a subscription -> 'a news option

(** {1 Coming back} *)

(** [position s] says what [s] has seen, in letters, digits and a [-]. A client
    can keep it to go on later. It shows how many messages the hub has had. *)
val position : 'a subscription -> string

(** [resume t position] goes on behind [position]. It is [None] when the hub
    cannot give everything since then: because it no longer has it, because
    [position] comes from another hub or from before the last start of the
    server, or because it is no position at all. *)
val resume : 'a t -> string -> 'a subscription option
