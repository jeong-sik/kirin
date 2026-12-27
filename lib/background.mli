(** Work that nobody waits for, see {!Request.background}. The log is the only one that hears
    what becomes of it. *)

(** Where the function runs. *)
type place =
  | Server  (** in the domain of the connection *)
  | Owner  (** in another one, see {!Owner} *)

(** [run place ~hold fn] is [fn] in the background. [hold run] calls [run] in a fiber of its
    own, at once or never, and says whether it does.

    The log says what [fn] raises, and also when it never begins, or is let go before its end.
    It gets this from the domain where [fn] runs: no other one knows how it has ended. When the
    server has cancelled [fn] there is no line, because the server says how many these are. *)
val run : place -> hold:((unit -> unit) -> bool) -> (unit -> unit) -> unit
