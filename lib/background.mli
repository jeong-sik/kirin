(** Work that nobody waits for, see {!Request.background}. The log is the only one that hears
    what becomes of it. *)

(** [run ~hold fn] is [fn] in the background. [hold run] calls [run] in a fiber of its own, at
    once or never, and says whether it does. What [fn] raises is in the log, and so is that
    nobody has called it. *)
val run : hold:((unit -> unit) -> bool) -> (unit -> unit) -> unit

(** [logged fn] is [fn], but what it raises goes to the log instead. Only when the fiber is
    cancelled, [Eio.Cancel.Cancelled] goes on. *)
val logged : (unit -> unit) -> unit -> unit
