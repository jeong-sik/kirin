(** Calls of the functions that an application has written. *)

(** [run what call] is [call ()], or [None] when that raises an exception. The log gets it
    then, with its backtrace and with [what] has failed. When the fiber of the call is
    cancelled, that passes through, as Eio needs it. *)
val run : string -> (unit -> 'a) -> 'a option

(** What {!run} does with an exception. *)
val failed : string -> exn -> Printexc.raw_backtrace -> unit
