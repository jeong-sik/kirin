(** The fibers of a client: what goes on when a request has ended, and what several
    requests wait for.

    They run in the domain of the client. The functions below may be called in every
    domain. *)

type t

(** [create ~sw] is for fibers in [sw]. *)
val create : sw:Eio.Switch.t -> t

(** [start t fn] runs [fn] in a fiber, and does not wait for it. The end of the switch
    cancels it. An exception of [fn] would end the switch. *)
val start : t -> (unit -> unit) -> unit

(** Resolved when the switch ends. It still waits then for the fibers that cannot be
    cancelled. *)
val closing : t -> unit Eio.Promise.t
