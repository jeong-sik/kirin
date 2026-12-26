(** The name of one version of a response (RFC 9110, 8.8.3).

    A client that keeps a response sends its tag back later, and gets a 304
    without a body when the tag is still the same: see {!Conditional}. *)

type t = private
  | Strong of string  (** Two responses with this tag have the same bytes. *)
  | Weak of string
      (** Two responses with this tag say the same, but the bytes may differ. *)

(** [strong text] is for the exact bytes, such as [strong "rev-7"].
    @raise Invalid_argument if [text] has a space, a quotation mark or a control
    character. *)
val strong : string -> t

(** [weak text] is for the version of what a page shows, such as the number of a
    revision in a database, while the bytes also depend on other things. A
    download cannot go on where it stopped with it, and [If-Match] refuses it.
    @raise Invalid_argument as {!strong} does. *)
val weak : string -> t

(** [generate content] is the strong tag of a response with this body: the
    beginning of its SHA-256. *)
val generate : string -> t

(** [of_sha256 hash] is {!generate} for a body that was hashed already. *)
val of_sha256 : Digestif.SHA256.t -> t

(** [set tag response] is [response] with [tag] instead of the ETag that it had. *)
val set : t -> Response.t -> Response.t

(** The value of an ETag field: ["\"rev-7\""] or ["W/\"rev-7\""]. *)
val to_string : t -> string

(** [parse value] reads what {!to_string} writes. [None] for anything else, such
    as a tag without quotation marks. *)
val parse : string -> t option

(** [parse_list value] is every tag in the value of an [If-None-Match] or
    [If-Match] field. What is no tag is left out. *)
val parse_list : string -> t list

(** {1 Comparison} *)

(** [equal_strong a b] is [true] when both stand for the same bytes: they have
    the same text, and neither is weak. *)
val equal_strong : t -> t -> bool

(** [equal_weak a b] is [true] when both have the same text. *)
val equal_weak : t -> t -> bool
