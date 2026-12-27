(** Where the body of a message ends (RFC 9112 §6).

    The header fields decide it alone, whatever the method: a GET with a
    Content-Length has a body, and a POST without one has none. *)

type t =
  | Length of int  (** [Length 0] when the request announces no body. *)
  | Chunked

type error =
  | Bad_length  (** Content-Length is repeated, or is not a number. *)
  | Length_too_large  (** The number does not fit into an [int]. *)
  | Bad_coding
      (** Transfer-Encoding next to a Content-Length, in HTTP/1.0, or without
          [chunked] as its last coding. *)
  | Unsupported_coding  (** A coding before [chunked], such as [gzip]. *)

val pp_error : Format.formatter -> error -> unit

(** The status that tells the client about the error. *)
val error_status : error -> Http.Status.t

(** [of_request version headers] is for a request with these fields. After an [Error] its
    end is unknown, and the connection has to be closed. *)
val of_request : Head_text.version -> Http.Header.t -> (t, error) result

(** [announced ~version headers] is what the header fields of a message say about
    its body, and [None] when they do not mention one. For a request that means
    [Length 0], but a response without them ends with the connection, see
    {!Response_head.ending}. *)
val announced : version:Head_text.version -> Http.Header.t -> (t option, error) result

(** [length headers] is what Content-Length says alone, for HTTP/2: there the end of a body
    is marked in another way, and has to agree with this (RFC 9113 §8.1.1). *)
val length : Http.Header.t -> (int option, error) result
