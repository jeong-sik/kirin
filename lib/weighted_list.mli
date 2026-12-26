(** Header values that are lists of names with weights, such as
    [Accept-Encoding: gzip, br;q=0.5] (RFC 9110, sections 5.6.1 and 12.4.2).
    Internal to the library. *)

(** [parse value] is every element without its weight, and the weight, in the
    order of the header. Weights are in thousandths, from 0 to 1000: a qvalue has
    at most three decimals, so an [int] holds every weight exactly. An element
    without a weight has 1000. An element that is empty, or whose weight is not
    valid, is left out.

    Other parameters stay with their element: a media type may have some, as
    ["application/json;charset=utf-8"], but no coding and no language has any. *)
val parse : string -> (string * int) list
