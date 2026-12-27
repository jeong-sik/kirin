(* with
   type order = { id : int }
   module Mail : sig val send : order -> unit end
   module Client = Kirin_client *)
(** Traces: what a program does for a request, in which order and for how long, also when
    several programs work on it.

    {[
      let send_mail order =
        Kirin.Trace.span "send mail" ~attributes:[ ("order.id", `Int order.id) ] (fun () ->
          Mail.send order)

      (* For a look at the spans on your own machine. *)
      let export ~env spans =
        let json = Kirin.Trace.otlp spans ~resource:[ ("service.name", `String "shop") ] in
        Eio.Flow.copy_string (Yojson.Safe.to_string json ^ "\n") (Eio.Stdenv.stdout env)

      let () =
        Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        let tracer = Some (Kirin.Trace.create (export ~env)) in
        Kirin.run ~sw ~env ~config:{ Kirin.default_config with tracer } @@ Kirin.router routes
    ]}

    A trace is made of spans. Each has a name, a beginning and an end, and is a part of
    another one. A server that has a [tracer] in its {!Server.config} makes one for each
    request, and {!span} makes those inside of it. It finds by itself which one it is a part
    of: in a view, in the function of a stream, in {!Request.fork} and
    {!Request.background}. Only code in a thread of its own, or in another domain without
    {!Owner}, does not know it.

    A line of the {!Logger} that is written meanwhile has the ids of both.

    {1:request The span of a request}

    It begins with the first byte of the request and ends with the last one of the response.
    That of an event stream or of a WebSocket ends when they do. What {!Request.background}
    does later comes too late for {!add} and {!set_error}, and has to have a {!span} of its
    own, which is still a part of this one. The name is the method and
    the route, such as [GET /users/:id]. It has the attributes [http.request.method],
    [url.path] (without the query), [network.protocol.version], [http.route],
    [http.response.status_code], [client.address] and [error.type]. A 5xx is an error, and
    so is a response that is not whole, unless the client has left. A request that never got
    to the handler, such as one that could not be read, has no span.

    When whoever asks has a trace already, this is a part of it, and is kept or not as was
    decided there. They say so in the header [traceparent] of
    {{:https://www.w3.org/TR/trace-context-2/}W3C Trace Context}, and anybody can send that.
    A proxy that is reached from outside can take it away.

    @since 0.8.0
    @status stable *)

(** {1 Spans} *)

type value = [ `String of string | `Int of int | `Float of float | `Bool of bool ]

type kind = Span.kind =
  | Internal  (** Something inside of this program. *)
  | Server  (** The answer to somebody who waits for it. *)
  | Client  (** A question to another program: a request, a query. *)
  | Producer  (** A message that somebody will work on later. *)
  | Consumer  (** The work on such a message. *)

(** [span name fn] is [fn ()], as a part of the trace. When [fn] raises, the span has the
    exception as its [error], and the exception goes on.

    A name stands for many spans. What is different each time belongs into [attributes].
    OpenTelemetry has {{:https://opentelemetry.io/docs/specs/semconv/}names} for the usual
    ones.

    Where there is no trace, and in one that is not kept, this only calls [fn].
    @param kind is [Internal] unless given. *)
val span : ?kind:kind -> ?attributes:(string * value) list -> string -> (unit -> 'a) -> 'a

(** [add attributes] adds to the span that the code is in, which can be that of the request.
    For a name that is there already, the new value counts. *)
val add : (string * value) list -> unit

(** [set_error why] says that the span that the code is in has failed, where nothing raises:
    {[
      Kirin.Trace.span "find user" (fun () ->
        let found = find_user id in
        Result.iter_error (fun e -> Kirin.Trace.set_error (error_to_string e)) found;
        found)
    ]} *)
val set_error : string -> unit

(** What another program has to know to go on with this trace: the headers [traceparent] and
    [tracestate] for a request to it. Put a span of the kind [Client] around each request.
    There are none where there is no trace. *)
val headers : unit -> (string * string) list

(** {1 Where they go} *)

type span = Span.t = {
  trace_id : string;  (** 32 hexadecimal digits, the same for the whole trace. *)
  span_id : string;  (** 16 of them. *)
  parent_id : string option;  (** The [span_id] of what this is a part of. *)
  state : string list;  (** The members of [tracestate], from other tools. *)
  name : string;
  kind : kind;
  began : int;  (** Nanoseconds since 1970. *)
  ended : int;
  attributes : (string * value) list;
  error : string option;  (** Why it has failed. *)
}

type t = Span.tracer

(** [create export] keeps traces and gives their spans to [export] when they have ended:
    every 5 seconds, or as soon as there are 512.

    [export] is called in one fiber, with up to 512 spans, and not again before it has
    returned. It may wait for the program that collects them, with functions of Eio: no
    request waits for it. After 30 seconds it is cancelled. What waits in another way, as
    [print_endline] does until somebody reads, holds up everything else in its domain. When
    [export] raises, its spans are lost, and the log says why. When 2,048 spans wait for it,
    the next ones are lost. What it does itself is in no trace.

    [sample] is the part of the traces that is kept, from [0.] to [1.], and [1.] unless
    given. It decides about a trace that begins here. For the same trace, every program with
    the same [sample] decides the same.
    @raise Invalid_argument for any other [sample]. *)
val create : ?sample:float -> (span list -> unit) -> t

(** How many spans this process has lost. *)
val lost : unit -> int

(** [otlp ~resource spans] is what a collector of OpenTelemetry takes: as the body of a POST
    to [/v1/traces] with the type [application/json], or as one line of a file. [resource]
    says who has made them. [service.name] has to be there. Others are
    [service.version] and [deployment.environment.name].

    With the library [kirin-client], whose module [Kirin_client] is [Client] here:
    {[
      let export client spans =
        let json = Kirin.Trace.otlp spans ~resource:[ ("service.name", `String "shop") ] in
        match
          Client.post client "http://localhost:4318/v1/traces" ~body:(Client.json json) ~retries:2
        with
        | Ok { status = `OK; _ } -> ()
        | Ok { status; _ } -> failwith ("the collector says " ^ Http.Status.to_string status)
        | Error error -> failwith ("no collector: " ^ Client.Error.to_string error)
    ]} *)
val otlp : resource:(string * value) list -> span list -> Yojson.Safe.t

(** {1 Without a server} *)

(** [exporting t ~clock ~mono_clock fn] is [fn ()], and spans are exported meanwhile. A
    server does this for its [tracer]. Here, a span that is in no other one begins a trace.

    When [fn] has ended, the last spans are exported, for up to 2 seconds. What is left then
    is {!lost}. A span that ends after that, in work that could not be cancelled, is not
    exported either, and does not count. *)
val exporting :
  t -> clock:_ Eio.Time.clock -> mono_clock:_ Eio.Time.Mono.t -> (unit -> 'a) -> 'a

(**/**)

(** So many seconds [exporting] may need after its function has ended. *)
val time_at_the_end : float
