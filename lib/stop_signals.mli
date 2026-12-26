(** SIGTERM and SIGINT, which ask the program to end.

    They are sent to the program and not to one of its servers. So there is one of
    this for the whole program, and everything that stops because of a signal is a
    part of it.

    From the first part to the last one the signals have handlers of Kirin. When a
    signal has come, an alarm (SIGALRM) ends the program if it is still there when
    its time is over. That stays so until the program has ended, or says with
    {!go_on} that it does not. *)

type part

(** [register ~within ()] is a part that needs [within] seconds after a signal, or
    [infinity]. The program has the time of the part that needs most.
    @param cleanup seconds that the program has once this part has stopped,
    however many of [within] are left then. *)
val register : within:float -> ?cleanup:float -> unit -> part

(** [unregister part] when it has stopped, or was never started. If it was the last
    one and no signal has come, the signals do what they did before. *)
val unregister : part -> unit

(** Whether a signal has come. *)
val has_come : unit -> bool

(** Returns when a signal has come. *)
val await : unit -> unit

(** [go_on ()] forgets the signal, when no part is left: there is no alarm any more,
    and the signals do what they did before. *)
val go_on : unit -> unit
