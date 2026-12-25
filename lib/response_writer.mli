(** Writes a {!Response.t} on an HTTP/1.x connection.

    Content-Length, Transfer-Encoding and Connection tell the client where
    the response ends and whether another one follows. They have to match the
    bytes that are sent, so they are decided here, from the body about to be
    written, and never copied from the response: a length that a handler or a
    middleware set earlier goes stale as soon as another middleware changes
    the body, and the client then waits for bytes that do not come. *)

(** How the client finds the end of the response. *)
type framing =
  | No_content
      (** The header section is the whole response: an answer to HEAD, or a
          1xx, 204 or 304 status (RFC 9110 §6.4.1). *)
  | Sized of int  (** [Content-Length] *)
  | Chunked  (** [Transfer-Encoding: chunked] *)
  | Until_close
      (** The end of the connection is the end of the body. For a streamed
          body of unknown length and a client that did not announce HTTP/1.1,
          which may not be sent chunks (RFC 9112 §6.1). *)

(** [framing ~meth ~version resp] is the framing of the answer [resp] to a
    request with method [meth] and HTTP version [version]. *)
val framing : meth:Http.Method.t -> version:Http.Version.t -> Response.t -> framing

(** [runs_writer framing resp] is [true] when {!write_body} will call the
    writer of a streamed body. *)
val runs_writer : framing -> Response.t -> bool

(** [asks_to_close resp] is [true] when the handler set [Connection: close]. *)
val asks_to_close : Response.t -> bool

(** [head ~meth ~version ~closes framing resp] is the status line and header
    section of [resp]. [closes] says that the server ends the connection
    after this response. *)
val head :
  meth:Http.Method.t ->
  version:Http.Version.t ->
  closes:bool ->
  framing ->
  Response.t ->
  Http.Response.t

(** A streamed body did not send the number of bytes its [length] declares.
    [written] is what it sent, with the chunk that went too far counted. *)
exception Length_mismatch of { declared : int; written : int }

(** [write_body ~flush oc framing resp] writes the body of [resp] after its
    header section, which the caller has written to [oc]. It calls [flush]
    after every {!slice_bytes} bytes and after every chunk of a streamed
    body, and goes on when [flush] returns, so at most one slice is copied
    into [oc] for a client that reads slowly. The header section leaves with
    the first of these calls.

    @raise Length_mismatch as described there. Exceptions of the body's
    writer pass through. In both cases the body is incomplete and the caller
    has to close the connection: nothing that marks its end was written. *)
val write_body :
  flush:(Eio.Buf_write.t -> unit) -> Eio.Buf_write.t -> framing -> Response.t -> unit

(** Bytes of the body handed to the connection between two calls of [flush]:
    64 KiB. *)
val slice_bytes : int
