(** A time that comes once a day, in a place with one offset from UTC all year. *)

type t

(** [make ~by ~at:(hour, minute) ~utc_offset] is that time in a place that is
    [utc_offset] hours ahead of UTC.
    @raise Invalid_argument if there is no such time or offset. The text begins with
    [by], the function that a program has called. *)
val make : by:string -> at:int * int -> utc_offset:float -> t

(** [next t ~after] is the first time after [after], both in seconds since 1970. These
    have no leap seconds, so all days are equally long. *)
val next : t -> after:float -> float

(** Seconds *)
val minute : float

val hour : float
val day : float
