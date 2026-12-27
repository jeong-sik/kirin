(** Content with what a 200 says about it (RFC 9110, 3.2), and the answer to a
    request for it. Files, handlers and finished responses all come through here.
    Internal to the library. *)

type content =
  | From_start of Response.body  (** Can only be sent from its beginning. *)
  | Anywhere of { length : int; part : Request.t -> Byte_range.part -> Response.body }
      (** [part req part] is what this request gets. *)

type t = {
  etag : Etag.t option;
  last_modified : float option;
  headers : Http.Header.t;  (** The ones of a 200, with the two above. *)
  content : content;
}

(** A string can be sent from any position on, a stream cannot. A part of a string is a
    stream that copies 64 KiB at a time. *)
val content_of_body : Response.body -> content

(** [answer req t] is a 200 or 206 with the content or a part of it, a 304 when
    the client has it, a 412 when the client expected something else, or a 416
    when the content ends before the part that the client wants. *)
val answer : Request.t -> t -> Response.t

(** {1 The steps of [answer]}

    For a content that is made only when it is needed. *)

(** [send req t] is the answer when {!Precondition.check} says [Go_on]. *)
val send : Request.t -> t -> Response.t

(** [not_modified headers] is the 304 instead of a 200 with these [headers]. It
    keeps what a cache takes over from it, such as ETag, Cache-Control, Expires,
    Content-Location and Vary, and drops what describes the content that is not
    there (RFC 9110, 15.4.5). *)
val not_modified : Http.Header.t -> Response.t

(** [failed headers] is the 412. *)
val failed : Http.Header.t -> Response.t
