(** What is known about the request that a fiber works for.

    The log, the metrics and the tracer speak about every request, and they do it after
    the last byte of its response. A {!Request.t} is made later than its first byte, not
    at all when its head cannot be read, and is gone at the end. So the server makes one
    of these at the first byte, and who finds something out writes it down here. *)

type t = {
  mutable id : string;
  mutable client : Ip.t option;
  mutable route : string option;
  mutable refused : string option;
}

val make : Ip.t option -> t

(** [inside t fn] is [fn ()]. Meanwhile, [t] is the {!current} one in this fiber and in
    those that it makes. *)
val inside : t -> (unit -> 'a) -> 'a

(** [None] when this is not for a request, and in another domain or thread than the one
    of the request, until somebody has called {!inside} there. It works without an event
    loop. *)
val current : unit -> t option

(** [carried fn] is [fn], {!inside} what is {!current} here, wherever it is called. *)
val carried : (unit -> 'a) -> unit -> 'a

(** [refused t why] writes down for the line about the request what the client has done
    wrong, or that the server had too much to do. The beginning of a long text is kept. *)
val refused : t option -> string -> unit

(** Whether somebody else may choose this id for a request. It goes into a header and
    into the log: 1 to 128 letters, digits and [-_.:;=/+@]. *)
val may_be_id : string -> bool
