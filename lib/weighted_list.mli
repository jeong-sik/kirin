(** Header values that are lists of names with weights, such as
    [Accept-Encoding: gzip, br;q=0.5] (RFC 9110, sections 5.6.1 and 12.4.2).
    Internal to the library. *)

(** [parse value] is the name and the weight of every element, in the order of
    the header. Weights are in thousandths, from 0 to 1000: a qvalue has at
    most three decimals, so an [int] holds every weight exactly. An element
    without a weight has 1000. An element that is empty, or whose parameters
    are not exactly one valid weight, is left out. *)
val parse : string -> (string * int) list
