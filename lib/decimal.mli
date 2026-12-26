(** Floats as decimal text. Internal to the library: [Template] and [I18n]
    print numbers with it. *)

(** A finite number in decimal notation. *)
type t

(** [of_float f] is [f] rounded to as few digits as possible while it still
    reads back as [f], so [0.1] stays [0.1]. [None] for NaN and the
    infinities. *)
val of_float : float -> t option

(** [to_string t] is [10], [-0.5] or [12345678901234]: never an exponent,
    and no point without digits after it. *)
val to_string : t -> string

(** [round ~fraction_digits t] has at most so many digits after the point. A
    five in the next place rounds away from zero: the amount [1.005] is
    [1.01]. *)
val round : fraction_digits:int -> t -> t

(** {1 Parts} *)

(** Zero is not negative, also if it is the result of {!round}. *)
val is_negative : t -> bool

(** The digits before the point, at least one. *)
val integer_part : t -> string

(** The digits after the point, without zeros at the end. *)
val fraction_part : t -> string
