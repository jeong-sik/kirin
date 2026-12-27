(** Spans, and how each one finds the one that it is a part of. {!Trace} is what an
    application sees of this. *)

type value = [ `String of string | `Int of int | `Float of float | `Bool of bool ]

type kind =
  | Internal
  | Server
  | Client
  | Producer
  | Consumer

type t = {
  trace_id : string;
  span_id : string;
  parent_id : string option;
  state : string list;
  name : string;
  kind : kind;
  began : int;
  ended : int;
  attributes : (string * value) list;
  error : string option;
}

(** {1 Where they go} *)

type tracer

val tracer : sample:float -> (t list -> unit) -> tracer

(** Whether no span waits to be exported. *)
val is_empty : tracer -> bool

(** Returns when one waits, or as many as are exported together. *)
val await : tracer -> [ `One | `Batch ] -> unit

(** Exports the next ones, when nobody else does, and returns how many there were. What
    the function of the tracer raises goes through, and its spans are lost. So does
    {!Eio.Time.Timeout}, when it has not returned within [limit]. *)
val export : tracer -> limit:Eio.Time.Timeout.t -> int

(** Counts all that wait as lost. *)
val give_up : tracer -> unit

(** How many this one has lost. *)
val lost : tracer -> int

(** And how many all together, in this process. *)
val all_lost : unit -> int

(** {1 Where code runs}

    A variable of the fiber says in which span it is, so forks know it too. *)

(** Starts a clock that says how many nanoseconds have gone by since 1970. It does not
    jump when somebody sets the time of the machine. *)
type clock = unit -> unit -> int

val clock : clock:_ Eio.Time.clock -> mono_clock:_ Eio.Time.Mono.t -> clock

(** [within tracer ~clock fn]: a span in [fn] that is in no other one begins a trace. *)
val within : tracer -> clock:clock -> (unit -> 'a) -> 'a

(** [carried fn] is [fn], for which the span is the one of here wherever it is called. *)
val carried : (unit -> 'a) -> unit -> 'a

val span : ?kind:kind -> ?attributes:(string * value) list -> string -> (unit -> 'a) -> 'a
val add : (string * value) list -> unit
val set_error : string -> unit
val headers : unit -> (string * string) list

(** The ids of the trace and of the span, for the log. [None] when nobody keeps them. *)
val ids : unit -> (string * string) option

(** {1 Requests}

    The span of a request begins with its first byte, when nobody knows yet who asks, and
    ends when the last byte of the response is out, long after the handler. *)

type request

(** [for_request tracer ~clock fn] is around everything for a request, from its first byte
    on. *)
val for_request : tracer -> clock:clock -> (request -> 'a) -> 'a

(** [asked request headers]: this is who asks. From here on there is a span. *)
val asked : request -> Http.Header.t -> unit

(** [answered request ~seconds name attributes] is the end of the span, so many [seconds]
    after it has begun. *)
val answered :
  request -> seconds:float -> ?error:string -> string -> (string * value) list -> unit
