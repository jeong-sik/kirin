(** The head of a request: the request line and the header fields.

    The reader takes only what RFC 9112 allows a client to send. A proxy and a
    server that repair the same malformed head in two ways disagree on where
    the next request starts, and an attacker uses that to slip a request past
    the proxy (request smuggling). *)

type version = [ `HTTP_1_0 | `HTTP_1_1 ]

type target =
  | Resource of Target.t
  | Whole_server  (** ["OPTIONS *"] (RFC 9112 §3.2.4) *)

type t = private {
  meth : Http.Method.t;
  target : target;
  authority : string option;
      (** The host, with the port if it was sent, that the request names.
          [None] when the client left it empty, or sent none with HTTP/1.0. *)
  version : version;  (** A later 1.x counts as 1.1 (RFC 9110 §2.5). *)
  headers : Http.Header.t;
      (** As received, with two exceptions. Host always agrees with
          [authority]: the host of an absolute target takes the place of the one
          in the field (RFC 9112 §3.2.2). And Upgrade is not there in an
          HTTP/1.0 request, where it has to be ignored (RFC 9110 §7.8). *)
}

type error =
  | Bad_line_end  (** A line that does not end with CR LF. *)
  | Bad_request_line
  | Bad_target of Target.error
  | Bad_field
      (** Not ["name: value"]: a space before the colon, a value continued on
          the next line, a control character. *)
  | Bad_host  (** Missing, repeated or malformed (RFC 9112 §3.2). *)
  | Too_many_fields  (** More than {!max_fields}. *)
  | Target_too_long  (** The request line alone exceeds the buffer. *)
  | Fields_too_long  (** The head exceeds the buffer. *)
  | Unsupported_method  (** CONNECT, which asks for a proxy. *)
  | Unsupported_version  (** Not HTTP/1.x. *)

val pp_error : Format.formatter -> error -> unit

(** The status that tells the client about the error. *)
val error_status : error -> Http.Status.t

(** 100. *)
val max_fields : int

(** [read r] takes the next head off [r]. A head may be as long as
    {!Input.max_size}. One empty line in front of it is skipped
    (RFC 9112 §2.2).

    After an [Error], where the next request starts is unknown: the connection
    has to be closed.
    @raise End_of_file if the connection ends before the head does. *)
val read : Input.t -> (t, error) result

(** [wants_connection_kept t] is [true] when the client expects to use the
    connection for another request (RFC 9112 §9.3). *)
val wants_connection_kept : t -> bool

(** [expects_continue t] is [true] when the client waits for
    [100 Continue] before it sends the body (RFC 9110 §10.1.1). *)
val expects_continue : t -> bool
