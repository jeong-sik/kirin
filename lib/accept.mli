(** What a client can use: the header [Accept: text/html, application/json;q=0.9]
    (RFC 9110, section 12.5.1). Internal to the library. *)

type t

(** [parse value] is what the header says. One that says nothing takes anything. *)
val parse : string -> t

(** [weight media_type accept] is how much the client wants [media_type], in thousandths as
    in {!Weighted_list}: 0 for not at all. The most specific range for it decides. *)
val weight : string -> t -> int

(** See {!Request.preferred}. *)
val preferred : string list -> t -> string option
