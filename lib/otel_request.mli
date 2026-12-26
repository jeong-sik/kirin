(** A request that is over, in the words of OpenTelemetry:
    {{:https://opentelemetry.io/docs/specs/semconv/http/}semantic conventions for HTTP}. *)

(** ["_OTHER"] for a method that nobody knows: a client can make up as many as it likes. *)
val method_ : Finished.t -> string

(** Why the request is no success for the server: the status of a 5xx, or the
    {!Finished.ending} of a response that is not whole. *)
val error_type : Finished.t -> string option

(** {1 The span of the request} *)

(** ["GET /users/:id"], and never with the path itself. *)
val name : Finished.t -> string

val attributes : Finished.t -> (string * Span.value) list

(** {!error_type}, but a client that has left is no error: that is how most event streams
    end. *)
val error : Finished.t -> string option
