(** Language tags (RFC 5646) and how they match (RFC 4647). Internal to the
    library: [I18n] names locales with them. *)

(** [is_locale text] is whether [text] is a language of two or three letters,
    then parts of letters and digits after hyphens, each at most eight long. *)
val is_locale : string -> bool

(** Tags that differ only in the case of letters are equal. *)
val compare : string -> string -> int

(** [ranges header] are the languages of an [Accept-Language] header, the
    preferred ones first. Those with the weight 0, [*], and malformed elements
    are left out. *)
val ranges : string -> string list

(** [choose ~available ~default header] is the tag for this header; see
    [I18n.detect_locale]. The time is proportional to the length of the header
    times the number of tags. *)
val choose : available:string list -> default:string -> string -> string
