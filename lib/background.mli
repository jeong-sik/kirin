(** Work that nobody waits for, see {!Request.background}. The log is the only one that hears
    what becomes of it. *)

(** [run ~hold ~held_by fn] is [fn] in the background. [hold run] calls [run] in a fiber of its
    own, at once or never, and says whether it does. What [fn] raises is in the log. When it is
    never called the log says that too: [held_by], such as ["the server"], has stopped. *)
val run : hold:((unit -> unit) -> bool) -> held_by:string -> (unit -> unit) -> unit

(** [logged fn] is [fn], but what it raises goes to the log instead. Only when the fiber is
    cancelled, [Eio.Cancel.Cancelled] goes on. *)
val logged : (unit -> unit) -> unit -> unit
