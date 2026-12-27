type level = Debug | Info | Warn | Error

type entry = {
  time : float;
  level : level;
  source : string option;
  message : string;
  context : (string * Yojson.Safe.t) list;
  backtrace : string option;
  request_id : string option;
  trace_id : string option;
  span_id : string option;
}

(* -- Settings --------------------------------------------------------------- *)

type format = [ `Json | `Text ]
type place = { channel : out_channel; is_terminal : bool }

type settings = {
  min_level : level;
  format : format option;
  output : place;
  errors : place option;
  redirect : (entry -> unit) option;
}

let place channel =
  let is_terminal =
    try Unix.isatty (Unix.descr_of_out_channel channel) with Unix.Unix_error _ -> false
  in
  { channel; is_terminal }

let settings =
  Atomic.make
    { min_level = Info; format = None; output = place stderr; errors = None; redirect = None }

let rec change fn =
  let before = Atomic.get settings in
  if not (Atomic.compare_and_set settings before (fn before)) then change fn

let configure ?min_level ?format ?output ?errors () =
  let or_else before said = if Option.is_some said then said else before in
  let is_elsewhere = Option.is_some output || Option.is_some errors in
  change (fun before ->
    {
      min_level = Option.value min_level ~default:before.min_level;
      format = or_else before.format format;
      output = Option.fold output ~none:before.output ~some:place;
      errors = or_else before.errors (Option.map place errors);
      redirect = (if Option.is_some output then None else before.redirect);
    });
  if is_elsewhere then Log_writer.flush ()

let redirect fn = change (fun before -> { before with redirect = Some fn })
let lost = Log_writer.lost

(* -- Lines ------------------------------------------------------------------ *)

let name_of_level = function
  | Debug -> "DEBUG"
  | Info -> "INFO"
  | Warn -> "WARN"
  | Error -> "ERROR"

let timestamp time =
  let t = Unix.gmtime time in
  let milliseconds = int_of_float ((time -. Float.floor time) *. 1000.) in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d.%03dZ" (t.tm_year + 1900) (t.tm_mon + 1)
    t.tm_mday t.tm_hour t.tm_min t.tm_sec milliseconds

let text name value = Option.to_list (Option.map (fun text -> (name, `String text)) value)

(* [says_all]: the values in [context] are in the message already. *)
let add_text buffer ~says_all entry =
  Printf.bprintf buffer "%s %-5s " (timestamp entry.time) (name_of_level entry.level);
  Option.iter (fun source -> Log_text.add buffer (source ^ ": ")) entry.source;
  Log_text.add buffer entry.message;
  List.iter
    (fun (name, value) ->
      Log_text.add buffer (" " ^ name ^ "=");
      Log_text.add_value buffer value)
    ((if says_all then [] else entry.context)
     @ text "request" entry.request_id
     @ text "trace" entry.trace_id);
  let add_below line =
    Buffer.add_string buffer "\n  ";
    Log_text.add buffer line
  in
  Option.iter
    (fun backtrace -> List.iter add_below (String.split_on_char '\n' backtrace))
    entry.backtrace

let add_json buffer entry =
  let context = if entry.context = [] then [] else [ ("context", `Assoc entry.context) ] in
  Log_text.add_json buffer
    (`Assoc
       (List.concat
          [ [ ("timestamp", `String (timestamp entry.time));
              ("level", `String (name_of_level entry.level)) ];
            text "source" entry.source;
            [ ("message", `String entry.message) ];
            context;
            text "request_id" entry.request_id;
            text "trace_id" entry.trace_id;
            text "span_id" entry.span_id;
            text "backtrace" entry.backtrace ]))

let line format ~says_all entry =
  let buffer = Buffer.create 256 in
  (match format with `Text -> add_text buffer ~says_all entry | `Json -> add_json buffer entry);
  Buffer.add_char buffer '\n';
  Buffer.contents buffer

(* -- Entries ---------------------------------------------------------------- *)

(* It is empty in a program that does not record any: see [Printexc.record_backtrace]. *)
let text_of_backtrace backtrace =
  match String.trim (Printexc.raw_backtrace_to_string backtrace) with
  | "" -> None
  | text -> Some text

let entry ?source ?(ctx = []) ?backtrace level message =
  let span = Span.ids () in
  {
    time = Unix.gettimeofday ();
    level;
    source;
    message;
    context = ctx;
    backtrace = Option.bind backtrace text_of_backtrace;
    request_id = Option.map (fun { Exchange.id; _ } -> id) (Exchange.current ());
    trace_id = Option.map fst span;
    span_id = Option.map snd span;
  }

(* This is about nobody's request, although one may have to write it. *)
let missing lines =
  let message = Printf.sprintf "%d lines are missing here: nobody has read the log" lines in
  { (entry Warn message) with request_id = None; trace_id = None; span_id = None }

let write { format; output; errors; _ } ~says_all entry =
  let { channel; is_terminal } =
    match entry.level with
    | Debug | Info -> output
    | Warn | Error -> Option.value errors ~default:output
  in
  let line =
    line (match format with Some format -> format | None -> if is_terminal then `Text else `Json)
  in
  Log_writer.write channel (line ~says_all entry) ~missing:(fun lines ->
    line ~says_all:false (missing lines))

let emit ?(says_all = false) entry =
  let settings = Atomic.get settings in
  match settings.redirect with
  | None -> write settings ~says_all entry
  | Some fn -> (
      try fn entry with
      | exn ->
        let backtrace = Printexc.get_raw_backtrace () in
        Log_writer.lose_one ();
        match exn with
        | Eio.Cancel.Cancelled _ when With_or_without_eio.is_cancelled () ->
          Printexc.raise_with_backtrace exn backtrace
        (* Nothing fails because somebody cannot write about it. *)
        | _ -> ())

let is_written level = level >= (Atomic.get settings).min_level

let log level ?ctx ?backtrace fmt =
  if is_written level then
    Printf.ksprintf (fun message -> emit (entry ?ctx ?backtrace level message)) fmt
  else Printf.ikfprintf ignore () fmt

let debug ?ctx ?backtrace fmt = log Debug ?ctx ?backtrace fmt
let info ?ctx ?backtrace fmt = log Info ?ctx ?backtrace fmt
let warn ?ctx ?backtrace fmt = log Warn ?ctx ?backtrace fmt
let error ?ctx ?backtrace fmt = log Error ?ctx ?backtrace fmt

let finished (request : Finished.t) =
  if is_written Info then
    emit ~says_all:true
      {
        (entry Info (Finished.to_string request) ~ctx:(Finished.fields request)) with
        request_id = Some request.id;
      }

(* -- Logs ------------------------------------------------------------------- *)

let level_of : Logs.level -> level = function
  | App | Info -> Info
  | Error -> Error
  | Warning -> Warn
  | Debug -> Debug

let value_of (Logs.Tag.V (def, value)) =
  (Logs.Tag.name def, `String (Format.asprintf "%a" (Logs.Tag.printer def) value))

(* As [Format.kasprintf], but lines end only where the text says so. *)
let in_one_line fn fmt =
  let buffer = Buffer.create 256 in
  let ppf = Format.formatter_of_buffer buffer in
  Format.pp_set_margin ppf max_int;
  Format.kfprintf (fun ppf -> Format.pp_print_flush ppf (); fn (Buffer.contents buffer)) ppf fmt

let reporter () =
  let report src level ~over return message =
    message (fun ?header ?(tags = Logs.Tag.empty) fmt ->
      let write text =
        let header = Option.map (fun text -> ("header", `String text)) header in
        let ctx = Option.to_list header @ Logs.Tag.fold (fun tag ctx -> value_of tag :: ctx) tags [] in
        emit (entry (level_of level) text ~source:(Logs.Src.name src) ~ctx);
        over ();
        return ()
      in
      in_one_line write fmt)
  in
  { Logs.report }

(* -- The server ------------------------------------------------------------- *)

let start sw =
  if Logs.reporter () == Logs.nop_reporter then Logs.set_reporter (reporter ());
  let stop = Log_writer.start () in
  Eio.Switch.on_release sw (fun () ->
    (* In a thread, so that other fibers go on while this one waits for the reader. It does not
       wait in line for one: a server also ends while calls hang that nobody can cancel. *)
    Fun.protect ~finally:stop (fun () -> With_or_without_eio.in_extra_thread Log_writer.flush))
