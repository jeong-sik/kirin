module Cells = Map.Make (struct
  type t = string list

  let compare = List.compare String.compare
end)

(* A cell holds what is counted for one combination of labels. *)
type ('a, 'cell) metric = {
  labels : (string * ('a -> string)) list;
  make : unit -> 'cell;
  cells : 'cell Cells.t Atomic.t;
}

let rec cell metric values =
  let cells = Atomic.get metric.cells in
  match Cells.find_opt values cells with
  | Some cell -> cell
  | None ->
    let added = Cells.add values (metric.make ()) cells in
    ignore (Atomic.compare_and_set metric.cells cells added : bool);
    cell metric values

let cell_of metric value = cell metric (List.map (fun (_, text_of) -> text_of value) metric.labels)

type 'a counter = ('a, int Atomic.t) metric
type 'a gauge = ('a, float Atomic.t) metric

(* A value is counted once, for the first bound that is not below it. *)
type distribution = {
  buckets : (float * int Atomic.t) list;
  above : int Atomic.t;
  sum : float Atomic.t;
}

type 'a histogram = ('a, distribution) metric

(* -- What there is ---------------------------------------------------------- *)

type value =
  | Number of float
  | Distribution of { buckets : (float * int) list; sum : float; count : int }

type family = {
  name : string;
  help : string;
  kind : [ `Counter | `Gauge | `Histogram ];
  series : ((string * string) list * value) list;
}

module Names = Set.Make (String)

type t = {
  lock : Mutex.t;  (* for the next two *)
  mutable taken : Names.t;
  mutable readers : (string * (unit -> family)) list;  (* the last one first *)
  sharing : Mutex.t;  (* for the next one *)
  mutable shared : Hmap.t;
}

let create () =
  {
    lock = Mutex.create ();
    taken = Names.empty;
    readers = [];
    sharing = Mutex.create ();
    shared = Hmap.empty;
  }

let is_name text =
  let is_letter = function 'a' .. 'z' | 'A' .. 'Z' | '_' -> true | _ -> false in
  let is_digit = function '0' .. '9' -> true | _ -> false in
  text <> "" && is_letter text.[0] && String.for_all (fun c -> is_letter c || is_digit c) text

let series_of kind name =
  match kind with
  | `Counter | `Gauge -> [ name ]
  | `Histogram -> [ name; name ^ "_bucket"; name ^ "_sum"; name ^ "_count" ]

let check kind name labels =
  let refuse_if wrong why =
    if wrong then invalid_arg (Printf.sprintf "Kirin.Metrics: %S: %s" name why)
  in
  refuse_if (not (is_name name)) "a name has letters, digits and _";
  refuse_if
    (String.ends_with ~suffix:"_total" name <> (kind = `Counter))
    "the names of counters end in _total, and no others";
  List.iter
    (fun label ->
      refuse_if (not (is_name label)) (Printf.sprintf "the label %S: letters, digits and _" label);
      refuse_if (String.starts_with ~prefix:"__" label) "labels with __ belong to Prometheus";
      refuse_if (kind = `Histogram && label = "le") "a histogram has a label le already")
    labels;
  refuse_if
    (List.compare_lengths (List.sort_uniq String.compare labels) labels <> 0)
    "a label is there twice"

let register t kind name ~help ~labels series =
  check kind name labels;
  let read () = { name; help; kind; series = series () } in
  let names = Names.of_list (series_of kind name) in
  Mutex.protect t.lock (fun () ->
    if not (Names.disjoint names t.taken) then
      invalid_arg (Printf.sprintf "Kirin.Metrics: %S is there already" name);
    t.taken <- Names.union names t.taken;
    t.readers <- (name, read) :: t.readers)

let make_metric t kind name ~help labels ~make ~value_of =
  let metric = { labels; make; cells = Atomic.make Cells.empty } in
  let names = List.map fst labels in
  let series () =
    Cells.bindings (Atomic.get metric.cells)
    |> List.map (fun (values, cell) -> (List.combine names values, value_of cell))
  in
  register t kind name ~help ~labels:names series;
  (* Without labels there is one series, and it is there from the beginning. *)
  if labels = [] then ignore (cell metric []);
  metric

let make_number t kind name ~help read =
  register t kind name ~help ~labels:[] (fun () ->
    List.map (fun number -> ([], Number number)) (Option.to_list (read ())))

(* -- Counters and gauges ---------------------------------------------------- *)

let counter_by t name ~help labels : _ counter =
  make_metric t `Counter name ~help labels
    ~make:(fun () -> Atomic.make 0)
    ~value_of:(fun count -> Number (float_of_int (Atomic.get count)))

let counter t name ~help : unit counter = counter_by t name ~help []
let counter_of t name ~help read = make_number t `Counter name ~help (fun () -> Some (read ()))

let inc ?(by = 1) (counter : _ counter) value =
  if by < 0 then invalid_arg "Kirin.Metrics.inc: a counter only goes up";
  ignore (Atomic.fetch_and_add (cell_of counter value) by : int)

let rec add_to number x =
  let before = Atomic.get number in
  if not (Atomic.compare_and_set number before (before +. x)) then add_to number x

let gauge_by t name ~help labels : _ gauge =
  make_metric t `Gauge name ~help labels
    ~make:(fun () -> Atomic.make 0.)
    ~value_of:(fun number -> Number (Atomic.get number))

let gauge t name ~help : unit gauge = gauge_by t name ~help []
let gauge_of t name ~help read = make_number t `Gauge name ~help (fun () -> Some (read ()))
let set (gauge : _ gauge) value x = Atomic.set (cell_of gauge value) x
let add (gauge : _ gauge) value x = add_to (cell_of gauge value) x

let info t name ~help labels =
  let labels = List.map (fun (label, text) -> (label, fun () -> text)) labels in
  set (gauge_by t name ~help labels) () 1.

(* -- Histograms ------------------------------------------------------------- *)

(* What OpenTelemetry advises for http.server.request.duration. *)
let default_buckets = [ 0.005; 0.01; 0.025; 0.05; 0.075; 0.1; 0.25; 0.5; 0.75; 1.; 2.5; 5.; 7.5; 10. ]

let rec ascend = function
  | a :: (b :: _ as rest) -> a < b && ascend rest
  | [ _ ] | [] -> true

let value_of_distribution { buckets; above; sum } =
  let add below (bound, count) =
    let up_to = below + Atomic.get count in
    (up_to, (bound, up_to))
  in
  let below, buckets = List.fold_left_map add 0 buckets in
  Distribution { buckets; sum = Atomic.get sum; count = below + Atomic.get above }

let histogram_by ?(buckets = default_buckets) t name ~help labels : _ histogram =
  if not (List.for_all Float.is_finite buckets && ascend buckets) then
    invalid_arg (Printf.sprintf "Kirin.Metrics: %S: the buckets do not ascend" name);
  make_metric t `Histogram name ~help labels ~value_of:value_of_distribution ~make:(fun () ->
    {
      buckets = List.map (fun bound -> (bound, Atomic.make 0)) buckets;
      above = Atomic.make 0;
      sum = Atomic.make 0.;
    })

let histogram ?buckets t name ~help : unit histogram = histogram_by ?buckets t name ~help []

let observe (histogram : _ histogram) value x =
  let { buckets; above; sum } = cell_of histogram value in
  (match List.find_opt (fun (bound, _) -> x <= bound) buckets with
   | Some (_, count) -> Atomic.incr count
   | None -> Atomic.incr above);
  add_to sum x

let nanoseconds_in_a_second = 1e9

let time histogram value ~clock fn =
  let start = Eio.Time.Mono.now clock in
  Fun.protect fn ~finally:(fun () ->
    let took = Mtime.span start (Eio.Time.Mono.now clock) in
    observe histogram value (Mtime.Span.to_float_ns took /. nanoseconds_in_a_second))

(* -- Reading ---------------------------------------------------------------- *)

let read t =
  let readers = Mutex.protect t.lock (fun () -> t.readers) in
  List.rev readers
  |> List.filter_map (fun (name, read) ->
    try Some (read ()) with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | exn ->
      let backtrace = Printexc.get_raw_backtrace () in
      Logger.error ~backtrace "The metric %s cannot be read: %s" name (Printexc.to_string exn);
      None)

let text_of_number x =
  if Float.is_nan x then "NaN"
  else if x = infinity then "+Inf"
  else if x = neg_infinity then "-Inf"
  else
    let is_exact text = float_of_string text = x in
    (* The first one that is the same number again. *)
    List.find is_exact
      [ Printf.sprintf "%.15g" x; Printf.sprintf "%.16g" x; Printf.sprintf "%.17g" x ]

(* What is not UTF-8 would make Prometheus refuse the whole answer. *)
let add_escaped buffer ~in_quotes text =
  let rec from i =
    if i < String.length text then begin
      let decoded = String.get_utf_8_uchar text i in
      (match Uchar.to_int (Uchar.utf_decode_uchar decoded) with
       | 0x0A -> Buffer.add_string buffer "\\n"
       | 0x5C -> Buffer.add_string buffer "\\\\"
       | 0x22 when in_quotes -> Buffer.add_string buffer "\\\""
       | _ -> Buffer.add_utf_8_uchar buffer (Uchar.utf_decode_uchar decoded));
      from (i + Uchar.utf_decode_length decoded)
    end
  in
  from 0

let add_line buffer name labels number =
  Buffer.add_string buffer name;
  if labels <> [] then begin
    List.iteri
      (fun i (label, value) ->
        Buffer.add_char buffer (if i = 0 then '{' else ',');
        Buffer.add_string buffer label;
        Buffer.add_string buffer "=\"";
        add_escaped buffer ~in_quotes:true value;
        Buffer.add_char buffer '"')
      labels;
    Buffer.add_char buffer '}'
  end;
  Printf.bprintf buffer " %s\n" number

let add_series buffer name (labels, value) =
  match value with
  | Number x -> add_line buffer name labels (text_of_number x)
  | Distribution { buckets; sum; count } ->
    List.iter
      (fun (bound, count) ->
        add_line buffer (name ^ "_bucket")
          (labels @ [ ("le", text_of_number bound) ])
          (string_of_int count))
      (buckets @ [ (infinity, count) ]);
    add_line buffer (name ^ "_sum") labels (text_of_number sum);
    add_line buffer (name ^ "_count") labels (string_of_int count)

let add_family buffer { name; help; kind; series } =
  if series <> [] then begin
    Printf.bprintf buffer "# HELP %s " name;
    add_escaped buffer ~in_quotes:false help;
    Printf.bprintf buffer "\n# TYPE %s %s\n" name
      (match kind with `Counter -> "counter" | `Gauge -> "gauge" | `Histogram -> "histogram");
    List.iter (add_series buffer name) series
  end

let export t =
  let buffer = Buffer.create 4096 in
  List.iter (add_family buffer) (read t);
  Buffer.contents buffer

let handler t (_ : Request.t) =
  Response.make (`String (export t))
  |> Response.with_headers
       [ ("content-type", "text/plain; version=0.0.4; charset=utf-8"); ("cache-control", "no-store") ]

module Private = struct
  let gauge_of_some t name ~help read = make_number t `Gauge name ~help read

  let once make =
    let key = Hmap.Key.create () in
    fun t ->
      Mutex.protect t.sharing (fun () ->
        match Hmap.find key t.shared with
        | Some made -> made
        | None ->
          let made = make t in
          t.shared <- Hmap.add key made t.shared;
          made)
end
