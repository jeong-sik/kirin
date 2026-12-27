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

type tracer = {
  export : t list -> unit;
  least : int;  (* see [is_kept] *)
  lock : Mutex.t;  (* for the next one *)
  waiting : t Queue.t;
  more : Eio.Condition.t;
  turn : Eio.Mutex.t;
  has_lost : int Atomic.t;
}

type clock = unit -> unit -> int

(* A span that has not ended. *)
type running = {
  context : Trace_context.t;  (* for those who are asked by it, so with its own id *)
  parent_id : string option;
  now : unit -> int;
  began : int;
  (* The last one first, each name once. Two domains can add some at the same time. *)
  attributes : (string * value) list Atomic.t;
  mutable error : string option;
}

type place = {
  tracer : tracer;
  clock : clock;
  mutable span : running option;
}

let key : place Eio.Fiber.key = Eio.Fiber.create_key ()

(* -- Where they go ---------------------------------------------------------- *)

(* What OpenTelemetry advises. *)
let batch = 512
let most_waiting = 2048

(* The last 14 digits of the id of a trace. *)
let numbers = 1 lsl 56

let tracer ~sample export =
  {
    export;
    least = int_of_float ((1. -. sample) *. float_of_int numbers);
    lock = Mutex.create ();
    waiting = Queue.create ();
    more = Eio.Condition.create ();
    turn = Eio.Mutex.create ();
    has_lost = Atomic.make 0;
  }

let all_have_lost = Atomic.make 0
let lost tracer = Atomic.get tracer.has_lost
let all_lost () = Atomic.get all_have_lost

let lose tracer n =
  let add number = ignore (Atomic.fetch_and_add number n : int) in
  add tracer.has_lost;
  add all_have_lost

let count tracer = Mutex.protect tracer.lock (fun () -> Queue.length tracer.waiting)
let is_empty tracer = count tracer = 0

let record tracer span =
  let count =
    Mutex.protect tracer.lock (fun () ->
      let count = Queue.length tracer.waiting + 1 in
      if count <= most_waiting then Queue.add span tracer.waiting;
      count)
  in
  if count > most_waiting then lose tracer 1
  (* Nobody has to wake up for the others. *)
  else if count = 1 || count = batch then Eio.Condition.broadcast tracer.more

let await tracer what =
  let least = match what with `One -> 1 | `Batch -> batch in
  Eio.Condition.loop_no_mutex tracer.more (fun () ->
    if count tracer >= least then Some () else None)

let take tracer ~most =
  Mutex.protect tracer.lock (fun () ->
    List.init (Int.min most (Queue.length tracer.waiting)) (fun _ -> Queue.take tracer.waiting))

let export tracer ~limit =
  Eio.Mutex.use_ro tracer.turn @@ fun () ->
  let spans = take tracer ~most:batch in
  let count = List.length spans in
  (* Without a place: a span about this one would have to be exported too. *)
  let export () = Eio.Fiber.without_binding key (fun () -> tracer.export spans) in
  try
    if count > 0 then Eio.Time.Timeout.run_exn limit export;
    count
  with exn ->
    let backtrace = Printexc.get_raw_backtrace () in
    lose tracer count;
    Printexc.raise_with_backtrace exn backtrace

let give_up tracer = lose tracer (List.length (take tracer ~most:most_waiting))

(* -- Beginning and ending --------------------------------------------------- *)

let nanoseconds seconds = int_of_float (seconds *. 1e9)

let clock ~clock ~mono_clock () =
  let began = nanoseconds (Eio.Time.now clock) and start = Eio.Time.Mono.now mono_clock in
  fun () ->
    began + Int64.to_int (Mtime.Span.to_uint64_ns (Mtime.span start (Eio.Time.Mono.now mono_clock)))

(* The part [sample] of all traces. Every program that looks at the same digits, as
   OpenTelemetry says, comes to the same result for a trace. *)
let is_kept tracer trace_id = int_of_string ("0x" ^ String.sub trace_id 18 14) >= tracer.least

let new_trace tracer =
  let trace_id = Random_id.long () in
  {
    Trace_context.trace_id;
    span_id = Random_id.short ();
    is_sampled = is_kept tracer trace_id;
    is_random = true;
    state = [];
  }

let begin_span ~now ~began tracer (parent : Trace_context.t option) =
  let context =
    match parent with
    | Some parent -> { parent with span_id = Random_id.short () }
    | None -> new_trace tracer
  in
  let parent_id = Option.map (fun (parent : Trace_context.t) -> parent.span_id) parent in
  { context; parent_id; now; began; attributes = Atomic.make []; error = None }

let rec add_to running attributes =
  let add all (name, value) = (name, value) :: List.remove_assoc name all in
  let before = Atomic.get running.attributes in
  let after = List.fold_left add before attributes in
  if not (Atomic.compare_and_set running.attributes before after) then add_to running attributes

(* [error] counts more than what the span has said of itself. *)
let end_span tracer running ~ended ?error kind name =
  let { context; parent_id; began; attributes; error = said; _ } = running in
  let { Trace_context.trace_id; span_id; state; is_sampled; _ } = context in
  let error = if Option.is_some error then error else said in
  if is_sampled then
    record tracer
      {
        trace_id; span_id; parent_id; state; name; kind; began; ended;
        attributes = List.rev (Atomic.get attributes);
        error = Option.map (Log_text.cut ~at:Log_text.max_from_client) error;
      }

(* -- Where code runs -------------------------------------------------------- *)

let here () =
  match Eio.Fiber.get key with
  | place -> place
  | exception Effect.Unhandled _ -> None

let within tracer ~clock fn = Eio.Fiber.with_binding key { tracer; clock; span = None } fn

let carried fn =
  match here () with
  | None -> fn
  | Some place -> fun () -> Eio.Fiber.with_binding key place fn

let why_it_failed = function
  | Eio.Cancel.Cancelled _ -> "cancelled"
  | exn -> Printexc.to_string exn

let span ?(kind = Internal) ?(attributes = []) name fn =
  match here () with
  | None | Some { span = Some { context = { is_sampled = false; _ }; _ }; _ } -> fn ()
  | Some ({ tracer; clock; span = outer } as place) -> (
      let now = match outer with Some { now; _ } -> now | None -> clock () in
      let parent = Option.map (fun { context; _ } -> context) outer in
      let running = begin_span tracer parent ~now ~began:(now ()) in
      add_to running attributes;
      let end_span error = end_span tracer running ~ended:(now ()) ?error kind name in
      match Eio.Fiber.with_binding key { place with span = Some running } fn with
      | result -> end_span None; result
      | exception exn ->
        let backtrace = Printexc.get_raw_backtrace () in
        end_span (Some (why_it_failed exn));
        Printexc.raise_with_backtrace exn backtrace)

let current () = Option.bind (here ()) (fun place -> place.span)
let add attributes = Option.iter (fun running -> add_to running attributes) (current ())
let set_error why = Option.iter (fun running -> running.error <- Some why) (current ())

let headers () =
  match current () with
  | Some { context; _ } -> Trace_context.to_headers context
  | None -> []

let ids () =
  match current () with
  | Some { context = { trace_id; span_id; is_sampled = true; _ }; _ } -> Some (trace_id, span_id)
  | Some _ | None -> None

(* -- Requests --------------------------------------------------------------- *)

type request = { place : place; now : unit -> int; began : int }

let for_request tracer ~clock fn =
  let now = clock () in
  let place = { tracer; clock; span = None } in
  Eio.Fiber.with_binding key place (fun () -> fn { place; now; began = now () })

let asked { place; now; began } headers =
  place.span <- Some (begin_span place.tracer (Trace_context.of_headers headers) ~now ~began)

let answered { place; began; _ } ~seconds ?error name attributes =
  Option.iter
    (fun running ->
      add_to running attributes;
      end_span place.tracer running ~ended:(began + nanoseconds seconds) ?error Server name)
    place.span
