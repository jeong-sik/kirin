(** Floats as decimal text. Internal to the library: [Template] prints
    numbers with it. *)

(** A finite number in decimal notation. *)
type t

(** [of_float f] is [f] rounded to as few digits as possible while it still
    reads back as [f], so [0.1] stays [0.1]. [None] for NaN and the
    infinities. *)
val of_float : float -> t option

(** [to_string t] is [10], [-0.5] or [12345678901234]: never an exponent,
    and no point without digits after it. *)
val to_string : t -> string
