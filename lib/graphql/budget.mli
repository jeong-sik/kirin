(** How large the parts of one operation may be together.

    {!Limits} is about the number of fields, and that does not say how long their checks
    take, or how long an answer is. 5,000 fields can each use a variable with a list of
    10,000 numbers, and each error of a field has the names of all fields around it. *)

type t

(** [create limit refusal] is for [limit] units. [refusal] tells the client what there was
    too much of. *)
val create : int -> string -> t

(** @raise Refusal.Refused when nothing is left. *)
val spend : t -> int -> unit

(** {1 Units} *)

(** 0 for the usual name, and one for each 64 bytes of a longer text. *)
val blocks : string -> int

(** One for a value, one for each value inside of it, and {!blocks} for their texts.
    @raise Refusal.Refused for this reason, if [value] is nested deeper than
    {!check_nesting} allows, or has a number that is not finite. *)
val size : Refusal.reason -> Graphql_parser.value -> int

(** @raise Refusal.Refused for this reason, if a value stands inside of more than 64 lists
    and objects. *)
val check_nesting : Refusal.reason -> int -> unit

(** @raise Refusal.Refused for a number that was too large for a [float]. *)
val check_number : Refusal.reason -> float -> unit
