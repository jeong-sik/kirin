(** What the head of a request and the head of a response have in common: lines
    that end with CR LF, a version, and header fields (RFC 9112 §2.1). {!Head} and
    {!Response_head} are made of it. *)

type version = [ `HTTP_1_0 | `HTTP_1_1 ]

type error =
  | Bad_line_end  (** A line that does not end with CR LF. *)
  | First_line_too_long  (** The first line alone exceeds the buffer. *)
  | Too_long  (** The head exceeds the buffer. *)

(** [read r] takes the next head off [r], with the empty line at its end. A head
    may be as long as {!Input.max_size}.
    @raise End_of_file if the connection ends before the head does. *)
val read : Input.t -> (string, error) result

(** The functions below are for a text that {!read} has returned. *)

val first_line : string -> string

(** 100. *)
val max_fields : int

(** [fields text] is what follows the first line. [`Bad_field] is a line that is not
    ["name: value"]: with a space before the colon, a value continued from the line
    before, or a control character. *)
val fields : string -> (Http.Header.t, [ `Bad_field | `Too_many_fields ]) result

(** [version s] reads ["HTTP/1.1"]. A later 1.x counts as 1.1 (RFC 9110 §2.5). *)
val version : string -> (version, [ `Not_a_version | `Unsupported ]) result

(** [keeps_connection version headers] is [true] when the sender expects another
    message on the connection (RFC 9112 §9.3). *)
val keeps_connection : version -> Http.Header.t -> bool
