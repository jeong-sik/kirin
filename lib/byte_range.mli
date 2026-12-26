(** The part of a content that a request asks for (RFC 9110, 14). Internal to the
    library. *)

type part = { first : int;  (** counted from 0 *) length : int }

type choice =
  | Whole  (** 200 *)
  | Part of part  (** 206 *)
  | Outside  (** 416: the content ends before the part begins. *)

(** [choose ?etag ~length meth headers] reads [Range] and [If-Range] of a request
    for a content of [length] bytes, after {!Precondition.check} let it go on.

    The answer is the whole content, which is always right, for other methods
    than GET, for a content that is empty, for a field that is malformed, and for
    several parts at once. It is also the whole content when [If-Range] does not
    name the strong tag [etag]: the client has the beginning of another version
    then. A date in [If-Range] never matches, because a content can change twice
    within a second. *)
val choose : ?etag:Etag.t -> length:int -> Http.Method.t -> Http.Header.t -> choice
