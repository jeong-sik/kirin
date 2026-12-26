(** The body of a request, or of a response that a client reads.

    The bytes of a body can be taken off the connection only once. So there is
    one [t] for a request, shared by every copy of it: when a middleware has
    read the body with {!to_string}, the handler gets the same string.

    Only the domain of the connection can read from it. In another one, {!to_string} and
    {!source} raise [Invalid_argument] as long as {!to_string} has not read all of it. *)

type t

type error =
  | Too_large of { limit : int }  (** The body is longer than its {!limit}. *)
  | Cut_short  (** The connection ended before the body did. *)
  | Bad_chunk  (** The body is not in the chunked format it announced. *)
  | Timed_out  (** The client stopped sending. *)

(** The body cannot be read to its end. Whoever reads it again gets the same
    error. *)
exception Failed of error

val pp_error : Format.formatter -> error -> unit

(** The status that tells the client about the error. *)
val error_status : error -> Http.Status.t

(** [to_string t] is the whole body. The first call reads it; it is kept for
    the calls that follow.
    @raise Failed if the body cannot be read to its end.
    @raise Invalid_argument if a part of it was taken through {!source}. *)
val to_string : t -> string

(** [to_result t] is {!to_string} with [Failed] as an [Error]. *)
val to_result : t -> (string, error) result

(** [source t] reads the body from its start, as it arrives and without
    keeping it. For a body that {!to_string} has read, it reads the kept
    string. Reading raises [Failed], as {!to_string} does.

    Two sources of one body cannot take turns: a byte that one of them took is
    gone for the other, whose next read raises [Invalid_argument]. *)
val source : t -> Eio.Flow.source_ty Eio.Resource.t

(** The length the client announced; [None] for a chunked body. *)
val length : t -> int option

(** The number of bytes the body may have. *)
val limit : t -> int

(** [set_limit t n] applies to a body that nobody has started to read: a
    longer body is refused before its first byte is. *)
val set_limit : t -> int -> unit

(** {1 Making bodies} *)

val of_string : string -> t

(** [of_connection r framing ~ensure ~limit] is the body that starts at the
    next byte of [r]. It calls [ensure n] where it needs {!Input.ensure}[ r n],
    so that the connection can add a time limit to the wait. *)
val of_connection :
  Input.t -> Framing.t -> ensure:(int -> unit) -> limit:int -> t

(** What has arrived of a body, seen in the buffer where it is. *)
type decoder = {
  view : limit:int -> Cstruct.t;
      (** Waits until there is something, and is empty at the end of the body. It raises
          [Failed], also when the body is longer than [limit]. *)
  consume : int -> unit;  (** Takes that many bytes of the last view. *)
}

(** [read_by decoder ~length ~limit] is a body of which the client has announced
    [length]. *)
val read_by : decoder -> length:int option -> limit:int -> t

(** [until_end r ~ensure ~limit] is the body that starts at the next byte of [r] and
    goes on until the connection ends: until [ensure 1] raises [End_of_file]. When
    the connection was cut and not closed, [ensure] has to raise [Failed Cut_short]
    instead. Nothing else shows that a part of the body is missing. *)
val until_end : Input.t -> ensure:(int -> unit) -> limit:int -> t

(** The bytes a chunked body may spend on chunk extensions and trailer fields,
    which are read and dropped: 16 KiB, and one more for each byte of data. A
    stream that goes on for hours may have an extension in each of its chunks. *)
val max_chunk_extras : int

(** {1 For the connection, after the response} *)

(** [left t] is the number of bytes nobody has read, when the client announced
    the length. *)
val left : t -> int option

(** [discard t ~at_most] reads and drops the rest of the body, if that is no
    more than [at_most] bytes. It is [true] when the end of the body was
    reached, and the next request can be read. It does not wait for a rest
    that is known to be longer. *)
val discard : t -> at_most:int -> bool
