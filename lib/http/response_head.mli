(** The head of a response, as a client reads it: the status line and the header
    fields.

    Like {!Head}, it takes no text that two programs may read in two ways. A proxy
    that sees the end of a response elsewhere than the client gives it a part of
    the next one, which may be for somebody else. *)

type t = private {
  version : Head_text.version;
  status : Http.Status.t;
  headers : Http.Header.t;  (** As received. *)
}

type error =
  | Bad_line_end  (** A line that does not end with CR LF. *)
  | Bad_status_line
      (** Not ["HTTP/1.1 200 OK"]. The words after the number may be missing, with
          the space in front of them. *)
  | Bad_field
      (** Not ["name: value"]. One of them is a value continued on the next line,
          which RFC 9112 §5.2 lets a client put together: not every program does. *)
  | Too_many_fields  (** More than {!Head_text.max_fields}. *)
  | Too_long  (** The head exceeds the buffer. *)
  | Unsupported_version  (** Not HTTP/1.x. *)

val pp_error : Format.formatter -> error -> unit

(** [read r] takes the next head off [r]. A head may be as long as
    {!Input.max_size}. After an [Error] the connection cannot be used any more.
    @raise End_of_file if the connection ends before the head does. *)
val read : Input.t -> (t, error) result

(** Where the body ends (RFC 9112 §6.3). *)
type ending =
  | No_body
      (** The response to a HEAD, or one with a status that has none, whatever its
          fields say: 1xx, 204, and 304. *)
  | Framed of Framing.t
  | With_connection  (** The body goes on until the server closes the connection. *)

(** [ending ~meth t] is for the response to a request with the method [meth], which is
    not CONNECT: what follows the response to that one is no HTTP. After an [Error]
    nobody can say where the body ends. *)
val ending : meth:Http.Method.t -> t -> (ending, Framing.error) result

(** [keeps_connection t] is [true] when the server takes another request on the
    connection (RFC 9112 §9.3). *)
val keeps_connection : t -> bool
