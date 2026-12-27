(** What one program tells the next one about a trace: the header fields [traceparent] and
    [tracestate] of {{:https://www.w3.org/TR/trace-context-2/}W3C Trace Context}. *)

type t = {
  trace_id : string;  (** 32 hexadecimal digits. *)
  span_id : string;
      (** 16 of them, for the part of the trace that asks. The standard calls it
          [parent-id]. *)
  is_sampled : bool;  (** Whoever asks keeps what it finds out about this trace. *)
  is_random : bool;  (** At least the last 14 digits of [trace_id] are random. *)
  state : string list;
      (** The members of [tracestate], such as ["vendor=value"]: what the tracing tools on
          the way have written for themselves. *)
}

(** [None] when there is no [traceparent], or one that counts for nothing. A [tracestate]
    that is wrong counts for nothing by itself. Of one with more than 512 bytes, members
    are left out, as the standard says: first those with more than 128 bytes, and then the
    last ones. *)
val of_headers : Http.Header.t -> t option

(** For a request to another program. *)
val to_headers : t -> (string * string) list
