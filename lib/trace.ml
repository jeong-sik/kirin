type value = Span.value

type kind = Span.kind =
  | Internal
  | Server
  | Client
  | Producer
  | Consumer

type span = Span.t = {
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

type t = Span.tracer

let create ?(sample = 1.) export =
  if not (sample >= 0. && sample <= 1.) then
    invalid_arg (Printf.sprintf "Kirin.Trace.create: sample is %g, not from 0 to 1" sample);
  Span.tracer ~sample export

let span = Span.span
let add = Span.add
let set_error = Span.set_error
let headers = Span.headers
let lost = Span.all_lost

(* -- Exporting -------------------------------------------------------------- *)

let longest_wait = 5.
let time_for_a_batch = 30.
let time_at_the_end = 2.

let why_it_failed = function
  | Eio.Time.Timeout -> Printf.sprintf "the export has not ended within %gs" time_for_a_batch
  | exn -> "the export has failed: " ^ Printexc.to_string exn

(* What the log knows. It gets a line when spans begin to be lost, and one when that is
   over, and not one for each batch. *)
type health = {
  lost : int;  (* until now *)
  before : int option;  (* [lost] when that began, until it is over *)
}

let export_batch tracer ~mono_clock health =
  let limit = Eio.Time.Timeout.seconds mono_clock time_for_a_batch in
  let result =
    match Eio.Time.Timeout.run_exn limit (fun () -> Span.export tracer) with
    | count -> Ok count
    | exception exn ->
      let backtrace = Printexc.get_raw_backtrace () in
      Eio.Fiber.check ();
      Error (why_it_failed exn, Some backtrace)
  in
  let lost = Span.lost tracer in
  let result =
    match result with
    | Ok _ when lost > health.lost -> Error ("more are made than are exported", None)
    | Ok _ | Error _ -> result
  in
  match result, health.before with
  | Error (why, backtrace), None ->
    Logger.warn ?backtrace "Spans of traces are lost: %s" why;
    { lost; before = Some health.lost }
  | Ok count, Some before when count > 0 ->
    Logger.info "Spans of traces are exported again. %d were lost" (lost - before);
    { lost; before = None }
  | Error _, Some _ | Ok _, (Some _ | None) -> { health with lost }

let exporting tracer ~clock ~mono_clock fn =
  let sleep = Eio.Time.Mono.sleep mono_clock in
  let ended, end_it = Eio.Promise.create () in
  let has_ended () = Eio.Promise.await ended in
  let rec export_batches health =
    Eio.Fiber.first (fun () -> Span.await tracer `One) has_ended;
    Eio.Fiber.any
      [ (fun () -> Span.await tracer `Batch); (fun () -> sleep longest_wait); has_ended ];
    let health = export_batch tracer ~mono_clock health in
    if not (Eio.Promise.is_resolved ended && Span.is_empty tracer) then export_batches health
  in
  (* The end of [fn] is what ends this too, also when all is cancelled. *)
  let export_all () =
    Eio.Cancel.protect @@ fun () ->
    let before = Span.lost tracer in
    Eio.Fiber.first
      (fun () -> export_batches { lost = before; before = None })
      (fun () ->
        has_ended ();
        sleep time_at_the_end;
        Span.give_up tracer);
    match Span.lost tracer - before with
    | 0 -> ()
    | n -> Logger.warn "%d spans of traces were lost in all" n
  in
  let run () =
    Fun.protect ~finally:(Eio.Promise.resolve end_it) (fun () ->
      Span.within tracer ~clock:(Span.clock ~clock ~mono_clock) fn)
  in
  snd (Eio.Fiber.pair export_all run)

(* -- OTLP ------------------------------------------------------------------- *)

(* The JSON form of protocol buffers. An integer with 64 bits is a string there, and an
   enumeration is a number.
   https://opentelemetry.io/docs/specs/otlp/#json-protobuf-encoding *)

let text s = `String (Octets.to_utf_8 s)
let int64 n = `String (string_of_int n)

let double x =
  if Float.is_finite x then `Float x
  else `String (if Float.is_nan x then "NaN" else if x > 0. then "Infinity" else "-Infinity")

let attribute (name, value) : Yojson.Safe.t =
  let value =
    match value with
    | `String s -> ("stringValue", text s)
    | `Int n -> ("intValue", int64 n)
    | `Float x -> ("doubleValue", double x)
    | `Bool b -> ("boolValue", `Bool b)
  in
  `Assoc [ ("key", text name); ("value", `Assoc [ value ]) ]

let number_of_kind = function
  | Internal -> 1
  | Server -> 2
  | Client -> 3
  | Producer -> 4
  | Consumer -> 5

let status_of_error message =
  let error = 2 in
  `Assoc [ ("code", `Int error); ("message", text message) ]

let json_of_span span : Yojson.Safe.t =
  let { trace_id; span_id; parent_id; state; name; kind; began; ended; attributes; error } = span in
  let member name json = Some (name, json) in
  `Assoc
    (List.filter_map Fun.id
       [
         member "traceId" (`String trace_id);
         member "spanId" (`String span_id);
         (if state = [] then None else member "traceState" (`String (String.concat "," state)));
         Option.map (fun id -> ("parentSpanId", `String id)) parent_id;
         member "name" (text name);
         member "kind" (`Int (number_of_kind kind));
         member "startTimeUnixNano" (int64 began);
         member "endTimeUnixNano" (int64 ended);
         member "attributes" (`List (List.map attribute attributes));
         Option.map (fun message -> ("status", status_of_error message)) error;
       ])

let otlp ~resource spans : Yojson.Safe.t =
  let scope = `Assoc [ ("name", `String "kirin"); ("version", `String Version.version) ] in
  let of_scope = `Assoc [ ("scope", scope); ("spans", `List (List.map json_of_span spans)) ] in
  let resource = `Assoc [ ("attributes", `List (List.map attribute resource)) ] in
  let of_resource = `Assoc [ ("resource", resource); ("scopeSpans", `List [ of_scope ]) ] in
  `Assoc [ ("resourceSpans", `List [ of_resource ]) ]
