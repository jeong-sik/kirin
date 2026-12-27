(** Numbers about a program, for Prometheus and whatever reads its format.

    {[
      let metrics = Kirin.Metrics.create ()

      let signups =
        Kirin.Metrics.counter metrics "app_signups_total" ~help:"Accounts that were opened."

      type payment = Paid | Refused

      let payments =
        Kirin.Metrics.counter_by metrics "app_payments_total" ~help:"Payments."
          [ ("result", function Paid -> "paid" | Refused -> "refused") ]

      let sign_up _req =
        Kirin.Metrics.inc signups ();
        Kirin.Metrics.inc payments Paid;
        Kirin.text "Welcome"

      let () =
        Kirin.start ~config:{ Kirin.default_config with metrics = Some metrics }
        @@ Kirin.router
             [ Kirin.post "/signup" sign_up;
               Kirin.get "/metrics" (Kirin.Metrics.handler metrics) ]
    ]}

    Metrics are made when the program starts, also before there is an event loop. Any
    domain can count, and nobody waits for a lock.

    {1:labels Labels}

    A label splits a number: payments by their result. Every combination of values is a
    series of its own, which takes memory here and in Prometheus as long as the program
    runs. So a label has few values, and they come from the program: the route and never
    the path, the kind of an error and never its text. That is why a function makes the
    label out of a value of the program, and not out of a string.

    A series is there from its first use on. [inc payments Refused ~by:0] shows a 0 before
    somebody was refused.

    {1:server What the server counts}

    With [metrics] in its {!Server.config}, a server has these:
    - [http_server_request_duration_seconds], a histogram of the requests that are over, by
      [http_request_method], [http_route], [http_response_status_code] and [error_type].
      The time is that of {!Finished.t}, so a stream of an hour is in here with an hour.
      [error_type] is empty when all is well, or else the status of a 5xx, or why the
      response is not whole: [cut], [stalled], [client_left] or [stopped].
    - [http_server_active_requests], [kirin_requests_limit]: the requests that are not
      over yet, and how many there may be.
    - [kirin_unsent_responses], [kirin_unsent_response_bytes],
      [kirin_unsent_response_limit_bytes]: the responses that wait for their clients, how
      much that is, and how much it may be.
    - [kirin_requests_refused_total] by [reason]: a 503 because one of the two limits was
      reached, [requests] or [unsent].
    - [kirin_connections_total], [kirin_active_connections]: accepted since the start, and
      open now.
    - [kirin_connections_limit], [kirin_connections_limit_reached_total]: how many may be
      open, and how often all of these places were taken.
    - [kirin_accept_errors_total] by [error_type]: [no_resources], when the program had no
      descriptors or no memory left, and [connection_lost], when the client was gone
      before it was accepted.
    - [kirin_tls_failures_total] by [error_type]: [not_tls], when the client has sent
      something else, [refused] by one side, [timeout], and [connection_lost].
    - [kirin_upgraded_connections], [kirin_event_streams]: WebSockets, and event streams,
      that are open.
    - [kirin_background_tasks]: what {!Request.background} is doing.
    - [kirin_log_lines_lost_total], [kirin_spans_lost_total]: see {!Logger.lost} and
      {!Trace.lost}.
    - [process_cpu_seconds_total], [process_start_time_seconds] (when it began to serve),
      [process_open_fds], [process_resident_memory_bytes] (on Linux), [ocaml_gc_heap_bytes],
      [ocaml_gc_minor_collections_total], [ocaml_gc_major_collections_total].

    The names of the first two are those of OpenTelemetry, and the names of the process are
    those that the libraries of Prometheus have.

    These are the numbers of one process. All [domains] of a server count together, but each
    worker of a {!Cluster} counts for itself, and on the port that they share, any of them
    answers. So each one has to answer on a port of its own, as docs/API.md shows, or there
    is one process with several [domains].

    @since 1.0.0
    @status stable *)

(** A set of metrics. A program has one, and a test makes one for itself. *)
type t

val create : unit -> t

(** Making a metric raises [Invalid_argument]
    - for a name that is not made of letters, digits and [_], or begins with a digit;
    - for a counter whose name does not end in [_total], and for another metric whose name
      does;
    - for a name that is taken. A histogram takes three more: [x_bucket], [x_sum] and
      [x_count];
    - for a label that is there twice, begins with [__], or is called [le] in a histogram. *)

(** {1 Counters} *)

(** What only goes up: how often something has happened. *)
type 'a counter

val counter : t -> string -> help:string -> unit counter

(** [counter_by t name ~help labels] counts for each value of the {{!labels}labels}. *)
val counter_by : t -> string -> help:string -> (string * ('a -> string)) list -> 'a counter

(** [inc counter value] adds 1, or [by].
    @raise Invalid_argument if [by] is negative. *)
val inc : ?by:int -> 'a counter -> 'a -> unit

(** [counter_of t name ~help read] is for a number that somebody counts already: [read]
    is asked whenever somebody reads the metrics. When it raises, the metric is missing in
    the answer, and the log says why. *)
val counter_of : t -> string -> help:string -> (unit -> float) -> unit

(** {1 Gauges} *)

(** What goes up and down: how much there is now. *)
type 'a gauge

val gauge : t -> string -> help:string -> unit gauge
val gauge_by : t -> string -> help:string -> (string * ('a -> string)) list -> 'a gauge
val set : 'a gauge -> 'a -> float -> unit

(** [add gauge value x] adds [x], which can be negative. *)
val add : 'a gauge -> 'a -> float -> unit

(** As {!counter_of}:
    [gauge_of metrics "app_queue_length" ~help:"Mails to send."
       (fun () -> float (Queue.length mails))]. *)
val gauge_of : t -> string -> help:string -> (unit -> float) -> unit

(** [info t name ~help labels] is a gauge that is always 1, and says something with its
    labels, such as which version of a program runs:
    {[
      let build = [ ("version", "1.4.2"); ("commit", "b1946ac") ]
      let () = Kirin.Metrics.info metrics "app_build_info" ~help:"What runs here." build
    ]}
    {!Health.create} takes the same list. *)
val info : t -> string -> help:string -> (string * string) list -> unit

(** {1 Histograms} *)

(** How values are distributed, such as the time that something takes. Prometheus computes
    quantiles from it, also over several servers. *)
type 'a histogram

(** [buckets] are the upper bounds to count for, in ascending order. The next one, for
    everything, is always there. Unless given they fit the seconds of a request: 0.005,
    0.01, 0.025, 0.05, 0.075, 0.1, 0.25, 0.5, 0.75, 1, 2.5, 5, 7.5 and 10.
    @raise Invalid_argument also when they do not ascend, or one is not finite. *)
val histogram : ?buckets:float list -> t -> string -> help:string -> unit histogram

val histogram_by :
  ?buckets:float list ->
  t ->
  string ->
  help:string ->
  (string * ('a -> string)) list ->
  'a histogram

val observe : 'a histogram -> 'a -> float -> unit

(** [time histogram value ~clock fn] is [fn ()], and observes how many seconds that takes,
    also when it raises. *)
val time : 'a histogram -> 'a -> clock:_ Eio.Time.Mono.t -> (unit -> 'b) -> 'b

(** {1 Reading} *)

type value =
  | Number of float
  | Distribution of { buckets : (float * int) list; sum : float; count : int }
      (** How many values were not greater than each bound: a value counts for all bounds
          above it. [count] is all of them. *)

type family = {
  name : string;
  help : string;
  kind : [ `Counter | `Gauge | `Histogram ];
  series : ((string * string) list * value) list;  (** The labels of each value. *)
}

(** The metrics in the order in which they were made. What is counted meanwhile is there
    or not. *)
val read : t -> family list

(** The same in the {{:https://prometheus.io/docs/instrumenting/exposition_formats/}text
    format} of Prometheus. *)
val export : t -> string

(** Answers with {!export}. Who may ask is a matter of the route: these numbers tell a lot
    about a program. *)
val handler : t -> Request.t -> Response.t

(**/**)

(** For the library. *)
module Private : sig
  (** [once make] is [make], but calls it only once for each set of metrics. The next one
      who asks gets the same. *)
  val once : (t -> 'a) -> t -> 'a

  (** {!gauge_of} for what not every system can tell. The metric is missing then. *)
  val gauge_of_some : t -> string -> help:string -> (unit -> float option) -> unit
end
