(** The time of a test, and the event loop that makes it. *)

type time = {
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  mono_clock : Eio.Time.Mono.ty Eio.Resource.t;
  sleep : float -> unit;  (** For the test itself, see {!Kirin_testing.sleep}. *)
}

(** The time of an event loop that is there already. *)
val time_of : < clock : _ Eio.Time.clock ; mono_clock : _ Eio.Time.Mono.t ; .. > -> time

(** [run ~now fn] is {!Kirin_testing.run}. Everything in [sw] ends with [fn]. *)
val run : now:float -> (sw:Eio.Switch.t -> time -> 'a) -> 'a
