(* Numbers about a program, and what Prometheus reads of them. *)

module Logger = Kirin.Logger
module M = Kirin.Metrics
module Response = Kirin.Response
module S = Test_observed

let check = Alcotest.check
let number = Alcotest.float 0.

let check_value name expected ?labels metrics metric =
  check (Alcotest.option number) name expected (S.number ?labels metrics metric)

(* The buckets, and then the sum and how many values there were. *)
let distribution ?labels metrics name =
  match S.measured ?labels metrics name with
  | Some (Distribution { buckets; sum; count }) -> (buckets, (sum, count))
  | Some (Number _) | None -> Alcotest.failf "%s is no histogram" name

let check_distribution name expected ?labels metrics metric =
  check
    Alcotest.(pair (list (pair number int)) (pair number int))
    name expected
    (distribution ?labels metrics metric)

let refused name fn =
  match fn () with
  | exception Invalid_argument _ -> ()
  | _ -> Alcotest.failf "%s was not refused" name

(* -- Counting --------------------------------------------------------------- *)

type payment = Paid | Refused

let counters () =
  let metrics = M.create () in
  let signups = M.counter metrics "signups_total" ~help:"" in
  check_value "there from the beginning" (Some 0.) metrics "signups_total";
  M.inc signups ();
  M.inc signups () ~by:5;
  check_value "six" (Some 6.) metrics "signups_total";
  refused "going down" (fun () -> M.inc signups () ~by:(-1));
  let payments =
    M.counter_by metrics "payments_total" ~help:""
      [ ("result", function Paid -> "paid" | Refused -> "refused") ]
  in
  let paid = [ ("result", "paid") ] and refused = [ ("result", "refused") ] in
  check_value "nobody has paid yet" None ~labels:paid metrics "payments_total";
  M.inc payments Paid;
  M.inc payments Refused ~by:0;
  check_value "one has paid" (Some 1.) ~labels:paid metrics "payments_total";
  check_value "nobody was refused" (Some 0.) ~labels:refused metrics "payments_total"

let gauges () =
  let metrics = M.create () in
  let queue = M.gauge metrics "queue" ~help:"" in
  check_value "there from the beginning" (Some 0.) metrics "queue";
  M.set queue () 42.5;
  M.add queue () (-2.);
  check_value "set, and changed" (Some 40.5) metrics "queue";
  let rooms = M.gauge_by metrics "rooms" ~help:"" [ ("floor", string_of_int); ("side", fun _ -> "left") ] in
  M.add rooms 3 1.;
  M.set rooms 4 7.;
  let labels floor = [ ("floor", floor); ("side", "left") ] in
  check_value "the third floor" (Some 1.) ~labels:(labels "3") metrics "rooms";
  check_value "the fourth floor" (Some 7.) ~labels:(labels "4") metrics "rooms"

let numbers_of_others () =
  let metrics = M.create () and n = ref 1. in
  M.counter_of metrics "a_total" ~help:"" (fun () -> !n);
  M.gauge_of metrics "broken" ~help:"" (fun () -> failwith "a defect");
  M.gauge_of metrics "b" ~help:"" (fun () -> -. !n);
  n := 2.;
  let names = ref [] in
  let entries =
    S.entries_of (fun () -> names := List.map (fun (family : M.family) -> family.name) (M.read metrics))
  in
  check Alcotest.(list string) "the one that fails is missing" [ "a_total"; "b" ] !names;
  check
    Alcotest.(list string)
    "and the log says why"
    [ "The metric broken cannot be read: Failure(\"a defect\")" ]
    (List.map (fun { Logger.message; _ } -> message) entries);
  check_value "as it is now" (Some 2.) metrics "a_total";
  n := 3.;
  check_value "and now" (Some (-3.)) metrics "b"

let info () =
  let metrics = M.create () in
  let build = [ ("version", "1.4.2"); ("commit", "b1946ac") ] in
  M.info metrics "app_build_info" ~help:"" build;
  check_value "always 1" (Some 1.) ~labels:build metrics "app_build_info"

let histograms () =
  let metrics = M.create () in
  let weights = M.histogram metrics "weight" ~help:"" ~buckets:[ 1.; 2.5 ] in
  check_distribution "there from the beginning"
    ([ (1., 0); (2.5, 0) ], (0., 0))
    metrics "weight";
  List.iter (M.observe weights ()) [ 0.5; 1.; 1.5; 2.5; 3.; -1. ];
  check_distribution "a value counts for all bounds that are not below it"
    ([ (1., 3); (2.5, 5) ], (7.5, 6))
    metrics "weight";
  ignore (M.histogram metrics "seconds" ~help:"" : unit M.histogram);
  let buckets, _ = distribution metrics "seconds" in
  check
    Alcotest.(list number)
    "the buckets of OpenTelemetry"
    [ 0.005; 0.01; 0.025; 0.05; 0.075; 0.1; 0.25; 0.5; 0.75; 1.; 2.5; 5.; 7.5; 10. ]
    (List.map fst buckets)

let how_long_it_takes () =
  Eio_mock.Backend.run_full @@ fun env ->
  let clock = Eio.Stdenv.mono_clock env and metrics = M.create () in
  let durations = M.histogram_by metrics "seconds" ~help:"" ~buckets:[ 5. ] [ ("job", Fun.id) ] in
  let time seconds fn = M.time durations "import" ~clock (fun () -> Eio.Time.Mono.sleep clock seconds; fn ()) in
  check Alcotest.int "what the function returns" 7 (time 3. (fun () -> 7));
  (match time 60. (fun () -> raise Exit) with
   | exception Exit -> ()
   | () -> Alcotest.fail "the exception is gone");
  check_distribution "both are counted"
    ([ (5., 1) ], (63., 2))
    ~labels:[ ("job", "import") ]
    metrics "seconds"

(* The first use of a label makes a series, and that is where one domain could lose what
   another one has counted. *)
let several_domains () =
  let domains = 4 and rounds = 50 and labels = 100 in
  for round = 1 to rounds do
    let metrics = M.create () in
    let counter = M.counter_by metrics "c_total" ~help:"" [ ("n", string_of_int) ] in
    let gauge = M.gauge metrics "g" ~help:"" in
    let histogram = M.histogram metrics "h" ~help:"" ~buckets:[ 1. ] in
    let ready = Atomic.make 0 in
    let count () =
      Atomic.incr ready;
      while Atomic.get ready < domains do Domain.cpu_relax () done;
      for n = 1 to labels do
        M.inc counter n;
        M.add gauge () 1.;
        M.observe histogram () 1.
      done
    in
    List.iter Domain.join (List.init domains (fun _ -> Domain.spawn count));
    let name = Printf.sprintf "round %d" round in
    check
      Alcotest.(list (option number))
      name
      (List.init labels (fun _ -> Some (float domains)))
      (List.init labels (fun n ->
         S.number metrics "c_total" ~labels:[ ("n", string_of_int (n + 1)) ]));
    let all = domains * labels in
    check_value name (Some (float all)) metrics "g";
    check_distribution name ([ (1., all) ], (float all, all)) metrics "h"
  done

(* -- Names ------------------------------------------------------------------ *)

let names () =
  let metrics = M.create () in
  let counter ?(labels = []) name () =
    ignore (M.counter_by metrics name ~help:"" (List.map (fun label -> (label, Fun.id)) labels) : _ M.counter)
  and gauge name () = ignore (M.gauge metrics name ~help:"" : _ M.gauge)
  and histogram ?(labels = []) ?buckets name () =
    ignore
      (M.histogram_by ?buckets metrics name ~help:"" (List.map (fun label -> (label, Fun.id)) labels)
        : _ M.histogram)
  in
  List.iter
    (fun name -> refused (Printf.sprintf "the name %S" name) (gauge name))
    [ ""; "1a"; "a-b"; "a b"; "a:b"; "\xc3\xa9" ];
  refused "a counter without _total" (counter "signups");
  refused "a gauge with _total" (gauge "signups_total");
  refused "a histogram with _total" (histogram "signups_total");
  List.iter
    (fun label -> refused (Printf.sprintf "the label %S" label) (counter "a_total" ~labels:[ label ]))
    [ ""; "1a"; "a-b"; "a:b"; "__a" ];
  refused "a label twice" (counter "a_total" ~labels:[ "a"; "b"; "a" ]);
  refused "the label of a histogram" (histogram "h" ~labels:[ "le" ]);
  List.iter
    (fun buckets -> refused "buckets that do not ascend" (histogram "h" ~buckets))
    [ [ 2.; 1. ]; [ 1.; 1. ]; [ nan ]; [ 1.; infinity ]; [ neg_infinity; 1. ] ];
  check Alcotest.int "nothing of this is there" 0 (List.length (M.read metrics));
  (* None of them has taken a name either. *)
  counter "a_total" ~labels:[ "a"; "_b"; "le" ] ();
  gauge "_A9" ();
  histogram "h" ();
  refused "a name that is taken" (counter "a_total");
  refused "by another kind" (histogram "_A9");
  List.iter (fun name -> refused name (gauge name)) [ "h"; "h_bucket"; "h_sum"; "h_count" ];
  gauge "x_sum" ();
  refused "a histogram whose sum is taken" (histogram "x");
  gauge "x" ();
  check
    Alcotest.(list string)
    "in the order in which they were made" [ "a_total"; "_A9"; "h"; "x_sum"; "x" ]
    (List.map (fun (family : M.family) -> family.name) (M.read metrics))

(* -- What Prometheus reads -------------------------------------------------- *)

(* A reader that is as strict as the description of the format:
   https://prometheus.io/docs/instrumenting/exposition_formats/ *)
module Prometheus = struct
  (* The name of the series, its labels, and the number. *)
  type sample = string * (string * string) list * float

  (* The name, the help and the type. *)
  type family = string * string * string * sample list

  let is_in_name = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false

  let number = function
    | "+Inf" -> infinity
    | "-Inf" -> neg_infinity
    | "NaN" -> nan
    | text ->
      if not (String.for_all (function '0' .. '9' | '+' | '-' | '.' | 'e' -> true | _ -> false) text)
      then Alcotest.failf "%S is no number" text;
      float_of_string text

  let sample line : sample =
    let at = ref 0 in
    let next () = let c = line.[!at] in incr at; c in
    let expect c = if next () <> c then Alcotest.failf "no %C at %d in %S" c (!at - 1) line in
    let name () =
      let start = !at in
      while is_in_name line.[!at] do incr at done;
      String.sub line start (!at - start)
    in
    let rec text buffer =
      match next () with
      | '"' -> Buffer.contents buffer
      | '\\' ->
        Buffer.add_char buffer
          (match next () with
           | 'n' -> '\n'
           | ('\\' | '"') as c -> c
           | c -> Alcotest.failf "\\%c in %S" c line);
        text buffer
      | c -> Buffer.add_char buffer c; text buffer
    in
    let rec labels () =
      let label = name () in
      expect '=';
      expect '"';
      let value = text (Buffer.create 16) in
      match next () with
      | ',' -> (label, value) :: labels ()
      | '}' -> [ (label, value) ]
      | c -> Alcotest.failf "%C after a label in %S" c line
    in
    let series = name () in
    let labels = if line.[!at] = '{' then (expect '{'; labels ()) else [] in
    expect ' ';
    (series, labels, number (String.sub line !at (String.length line - !at)))

  let help_of text =
    let buffer = Buffer.create 16 in
    let rec from i =
      if i < String.length text then
        match text.[i], if i + 1 < String.length text then Some text.[i + 1] else None with
        | '\\', Some 'n' -> Buffer.add_char buffer '\n'; from (i + 2)
        | '\\', Some '\\' -> Buffer.add_char buffer '\\'; from (i + 2)
        | '\\', _ -> Alcotest.failf "a backslash alone in %S" text
        | c, _ -> Buffer.add_char buffer c; from (i + 1)
    in
    from 0;
    Buffer.contents buffer

  (* Each family has its HELP, its TYPE and then all of its samples. *)
  let read text : family list =
    let add families line =
      match String.split_on_char ' ' line, families with
      | "#" :: "HELP" :: name :: help, _ ->
        (name, help_of (String.concat " " help), "", []) :: families
      | [ "#"; "TYPE"; same; kind ], (name, help, "", []) :: rest when same = name ->
        (name, help, kind, []) :: rest
      | _, (name, help, kind, samples) :: rest when kind <> "" ->
        (name, help, kind, sample line :: samples) :: rest
      | _ -> Alcotest.failf "%S comes too early" line
    in
    match List.rev (String.split_on_char '\n' text) with
    | "" :: lines ->
      List.fold_left add [] (List.rev lines)
      |> List.rev_map (fun (name, help, kind, samples) -> (name, help, kind, List.rev samples))
    | _ -> Alcotest.fail "the last line has no end"

  (* What it should have read. *)
  let family_of { M.name; help; kind; series } : family =
    let samples_of (labels, value) =
      match (value : M.value) with
      | Number value -> [ (name, labels, value) ]
      | Distribution { buckets; sum; count } ->
        let bucket (bound, count) =
          let le = if bound = infinity then "+Inf" else Printf.sprintf "%g" bound in
          (name ^ "_bucket", labels @ [ ("le", le) ], float count)
        in
        List.map bucket (buckets @ [ (infinity, count) ])
        @ [ (name ^ "_sum", labels, sum); (name ^ "_count", labels, float count) ]
    in
    let kind = match kind with `Counter -> "counter" | `Gauge -> "gauge" | `Histogram -> "histogram" in
    (name, help, kind, List.concat_map samples_of series)
end

(* The example of the format's description, as far as it has these kinds. *)
let as_described () =
  let metrics = M.create () in
  let requests =
    M.counter_by metrics "http_requests_total" ~help:"The total number of HTTP requests."
      [ ("method", fst); ("code", fun (_, code) -> string_of_int code) ]
  in
  M.inc requests ("post", 200) ~by:1027;
  M.inc requests ("post", 400) ~by:3;
  let durations =
    M.histogram metrics "request_seconds" ~help:"With a \\ and\na new line." ~buckets:[ 0.05; 1. ]
  in
  M.observe durations () 0.0625;
  ignore (M.counter_by metrics "unused_total" ~help:"" [ ("a", Fun.id) ] : _ M.counter);
  check Alcotest.string "the text"
    {|# HELP http_requests_total The total number of HTTP requests.
# TYPE http_requests_total counter
http_requests_total{method="post",code="200"} 1027
http_requests_total{method="post",code="400"} 3
# HELP request_seconds With a \\ and\na new line.
# TYPE request_seconds histogram
request_seconds_bucket{le="0.05"} 0
request_seconds_bucket{le="1"} 1
request_seconds_bucket{le="+Inf"} 1
request_seconds_sum 0.0625
request_seconds_count 1
|}
    (M.export metrics)

let any_text =
  let open QCheck.Gen in
  let part =
    oneof
      [ map (String.make 1) char; pure "\""; pure "\\"; pure "\n"; pure "\\n"; pure "한글"; pure "}"; pure "," ]
  in
  map (String.concat "") (list_size (int_bound 6) part)

let any_number =
  QCheck.Gen.(
    oneof [ float; map float_of_int int; pure nan; pure infinity; pure neg_infinity; pure 0.1; pure 5e-324 ])

(* Whatever the labels, the help and the numbers are. *)
let it_reads_the_same =
  let any = QCheck.Gen.(triple any_text (list_size (int_bound 5) (pair any_text any_number)) any_number) in
  let print = QCheck.Print.(triple (Printf.sprintf "%S") (list (pair (Printf.sprintf "%S") string_of_float)) string_of_float) in
  QCheck.Test.make ~name:"Prometheus reads what was counted" ~count:1000 (QCheck.make ~print any)
    (fun (help, cells, x) ->
      let metrics = M.create () in
      let gauge = M.gauge_by metrics "g" ~help [ ("a", Fun.id); ("b", String.uppercase_ascii) ] in
      List.iter (fun (label, x) -> M.set gauge label x) cells;
      M.observe (M.histogram_by metrics "h" ~help [ ("a", Fun.id) ]) help x;
      let text = M.export metrics in
      let read = Prometheus.read text in
      if not (String.is_valid_utf_8 text) then QCheck.Test.fail_report "that is not UTF-8";
      let expected =
        List.filter (fun { M.series; _ } -> series <> []) (M.read metrics) |> List.map Prometheus.family_of
      in
      if List.for_all String.is_valid_utf_8 (help :: List.map fst cells) then compare read expected = 0
      else List.compare_lengths read expected = 0)

let over_http () =
  let metrics = M.create () in
  M.inc (M.counter metrics "a_total" ~help:"") ();
  let response = M.handler metrics (Kirin.Request.make `GET "/metrics") in
  check Alcotest.string "the text" (M.export metrics) (Response.body_to_string response);
  List.iter
    (fun (name, expected) ->
      check Alcotest.(option string) name (Some expected) (Response.header name response))
    [ ("content-type", "text/plain; version=0.0.4; charset=utf-8"); ("cache-control", "no-store") ]

let test name fn = Alcotest.test_case name `Quick fn

let () =
  Alcotest.run "metrics"
    [
      ( "counting",
        [
          test "counters" counters;
          test "gauges" gauges;
          test "numbers of others" numbers_of_others;
          test "info" info;
          test "histograms" histograms;
          test "how long it takes" how_long_it_takes;
          test "several domains" several_domains;
        ] );
      ("names", [ test "names" names ]);
      ( "for Prometheus",
        [
          test "as it is described" as_described;
          QCheck_alcotest.to_alcotest it_reads_the_same;
          test "over HTTP" over_http;
        ] );
    ]
