(** The conditions that a request sets on the version of what it asks for
    (RFC 9110, 13). Internal to the library. *)

type verdict =
  | Go_on
  | Not_modified  (** 304: the client has this version. *)
  | Failed  (** 412: the client expected another version. *)

(** GET and HEAD. The conditions of the others are about a change. *)
val reads : Http.Method.t -> bool

(** [check ?etag ?last_modified meth headers] looks at [If-Match],
    [If-Unmodified-Since], [If-None-Match] and [If-Modified-Since], in the order
    of RFC 9110, 13.2.2. [etag] and [last_modified] are those of the current
    version. When both are missing there is none, which is what [*] asks about.

    A date that is malformed or there twice counts as missing. *)
val check :
  ?etag:Etag.t -> ?last_modified:float -> Http.Method.t -> Http.Header.t -> verdict

(** [is_known headers etag] is [true] when [If-None-Match] names [etag]: the client has this
    version. *)
val is_known : Http.Header.t -> Etag.t -> bool
