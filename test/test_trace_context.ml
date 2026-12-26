(* What a server makes of the trace of whoever asks, and what it says to those whom it asks
   itself. Most cases are those of the W3C:
   https://github.com/w3c/trace-context/blob/main/test/test.py *)

module C = Test_client
module S = Test_served
module T = Test_responses
module Trace = Kirin.Trace

let check = Alcotest.check

(* The headers for a request to another program, from a handler that was asked with
   [headers]. *)
let outgoing headers =
  let seen = ref [] in
  let handler ~sleep:_ _ =
    Trace.span "a call" ~kind:Client (fun () -> seen := Trace.headers ());
    Kirin.text ""
  in
  let tracer = Some (Trace.create ignore) in
  let config = { Kirin.default_config with on_finished = ignore; tracer } in
  ignore (S.exchange ~config handler (C.request ~headers:(C.close @ headers) "/") : string);
  !seen

(* -- traceparent ------------------------------------------------------------ *)

let trace_id = "12345678901234567890123456789012"
let span_id = "1234567890123456"

let parent ?(version = "00") ?(trace_id = trace_id) ?(span_id = span_id) ?(flags = "01")
    ?(after = "") () =
  String.concat "-" [ version; trace_id; span_id; flags ] ^ after

(* What the next program reads, as strictly as it may. *)
let next headers =
  let is_id length id =
    String.length id = length
    && String.for_all (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false) id
    && String.exists (fun c -> c <> '0') id
  in
  match List.filter (fun (name, _) -> name = "traceparent") (outgoing headers) with
  | [ (_, value) ] -> (
      match String.split_on_char '-' value with
      | [ "00"; trace_id; span_id; flags ] when is_id 32 trace_id && is_id 16 span_id ->
        (trace_id, span_id, flags)
      | _ -> Alcotest.failf "%S" value)
  | fields -> Alcotest.failf "%d fields" (List.length fields)

let it_goes_on () =
  let check_goes_on ?(name = "traceparent") value =
    let trace, span, flags = next [ (name, value) ] in
    check Alcotest.string (name ^ ": " ^ value) trace_id trace;
    check Alcotest.bool (value ^ ": from another span") true (span <> span_id);
    check Alcotest.string (value ^ ": kept as well") "01" flags
  in
  check_goes_on (parent ());
  List.iter
    (fun name -> check_goes_on ~name (parent ()))
    [ "TraceParent"; "TrAcEpArEnT"; "TRACEPARENT" ];
  check_goes_on (parent ~version:"cc" ());
  check_goes_on (parent ~version:"cc" ~after:"-what-the-future-will-be-like" ());
  List.iter check_goes_on
    [ " " ^ parent (); "\t" ^ parent (); parent () ^ " "; parent () ^ "\t"; "\t " ^ parent () ^ " \t" ]

let it_begins_again () =
  let check_begins name headers =
    let trace, _, flags = next headers in
    List.iter
      (fun (_, value) -> check Alcotest.bool (name ^ ": " ^ value) false (T.contains value trace))
      headers;
    check Alcotest.string (name ^ ": random, and kept") "03" flags
  in
  check_begins "nobody has said anything" [];
  check_begins "said twice"
    [ ("traceparent", parent ()); ("traceparent", parent ~trace_id:(String.make 32 'a') ()) ];
  check_begins "another name" [ ("trace-parent", parent ()) ];
  check_begins "another name" [ ("trace.parent", parent ()) ];
  let check_value name value = check_begins name [ ("traceparent", value) ] in
  check_value "nothing" "";
  check_value "more than version 00 has" (parent ~after:"." ());
  check_value "more than version 00 has" (parent ~after:"-" ());
  check_value "more than version 00 has" (parent ~after:"-what-the-future-will-be-like" ());
  check_value "a later version" (parent ~version:"cc" ~after:".what-the-future-will-be-like" ());
  List.iter
    (fun version -> check_value "version" (parent ~version ()))
    [ "ff"; ".0"; "0."; "000"; "0000"; "0"; "0A" ];
  let digits n = String.sub (trace_id ^ trace_id) 0 n in
  List.iter
    (fun trace_id -> check_value "trace" (parent ~trace_id ()))
    [ String.make 32 '0'; "." ^ digits 31; digits 31 ^ "."; digits 33; digits 31; digits 31 ^ "A" ];
  List.iter
    (fun span_id -> check_value "span" (parent ~span_id ()))
    [ String.make 16 '0'; "." ^ digits 15; digits 15 ^ "."; digits 17; digits 15; digits 15 ^ "A" ];
  List.iter
    (fun flags -> check_value "flags" (parent ~flags ()))
    [ ".0"; "0."; "001"; "1"; "0A"; "" ]

(* Whether it is kept, and whether its id is random, is as it was. Nobody knows what the
   other flags mean. *)
let flags () =
  List.iter
    (fun (flags, expected) ->
      let trace, span, said = next [ ("traceparent", parent ~flags ()) ] in
      check Alcotest.string flags expected said;
      check Alcotest.string (flags ^ ": the same trace") trace_id trace;
      check Alcotest.bool (flags ^ ": from another span") true (span <> span_id))
    [ ("00", "00"); ("01", "01"); ("02", "02"); ("03", "03"); ("04", "00"); ("ff", "03") ]

(* -- tracestate ------------------------------------------------------------- *)

let state_after ?(name = "tracestate") lines =
  outgoing (("traceparent", parent ()) :: List.map (fun line -> (name, line)) lines)

let check_state what expected ?name lines =
  let headers = state_after ?name lines in
  check Alcotest.(option string) what expected (List.assoc_opt "tracestate" headers);
  (* Whatever is wrong here, the trace goes on. *)
  check Alcotest.bool (what ^ ": the trace") true
    (T.contains (List.assoc "traceparent" headers) trace_id)

let check_same line = check_state line (Some line) [ line ]
let check_dropped line = check_state line None [ line ]

let the_state () =
  check_same "foo=1,bar=2";
  check
    Alcotest.(option string)
    "without a trace" None
    (List.assoc_opt "tracestate" (outgoing [ ("tracestate", "foo=1") ]));
  List.iter
    (fun name -> check_state name None ~name [ "foo=1" ])
    [ "trace-state"; "trace.state" ];
  List.iter
    (fun name -> check_state name (Some "foo=1") ~name [ "foo=1" ])
    [ "TraceState"; "TrAcEsTaTe"; "TRACESTATE" ];
  check_state "nothing" None [ "" ];
  check_state "nothing at the end" (Some "foo=1") [ "foo=1"; "" ];
  check_state "nothing at the beginning" (Some "foo=1") [ ""; "foo=1" ];
  check_state "several lines" (Some "foo=1,bar=2,rojo=1,congo=2,baz=3")
    [ "foo=1,bar=2"; "rojo=1,congo=2"; "baz=3" ];
  check_same "foo=1,foo=1";
  check_same "foo=1,foo=2";
  check_state "spaces" (Some "foo=1,bar=2,baz=3") [ "foo=1 \t , \t bar=2, \t baz=3" ];
  check_state "tabs" (Some "foo=1,bar=2,baz=3") [ "foo=1\t \t,\t \tbar=2,\t \tbaz=3" ];
  List.iter
    (fun line -> check_state line (Some "foo=1") [ line ])
    [ " foo=1"; "\tfoo=1"; "foo=1 "; "foo=1\t"; "\t foo=1 \t" ]

let what_is_allowed () =
  let range first last = String.init (last - first + 1) (fun i -> Char.chr (first + i)) in
  let key = range 0x61 0x7a ^ "0123456789_-*/" in
  let value = range 0x20 0x2b ^ range 0x2d 0x3c ^ range 0x3e 0x7e in
  check_same (key ^ "=" ^ value);
  check_same (key ^ "@a-z0-9_-*/=" ^ value);
  List.iter check_same [ "foo@=1,bar=2"; "foo@@bar=1,bar=2"; "foo@bar@baz=1,bar=2"; "1=1" ];
  List.iter check_dropped
    [ "foo =1"; "FOO=1"; "foo.bar=1"; "@foo=1,bar=2"; "foo=bar=baz"; "foo=,bar=3"; "foo"; "=1";
      "foo=caf\xc3\xa9" ]

let how_much_is_allowed () =
  let members n = List.init n (fun i -> Printf.sprintf "bar%02d=%02d" i i) in
  let lines n = [ String.concat "," (members n) ] in
  check_state "32 members" (Some (List.hd (lines 32))) (lines 32);
  check_state "33 members" None (lines 33);
  check_same ("foo=1," ^ String.make 256 'z' ^ "=1");
  check_dropped ("foo=1," ^ String.make 257 'z' ^ "=1");
  check_same ("foo=1," ^ String.make 241 't' ^ "@" ^ String.make 14 'v' ^ "=1");
  check_same ("foo=1,z=" ^ String.make 256 '1');
  check_dropped ("foo=1,z=" ^ String.make 257 '1')

(* Not more than 512 bytes go on. *)
let too_much () =
  let member name length = name ^ "=" ^ String.make (length - 2) '1' in
  let check_left what expected members =
    check_state what (Some (String.concat "," expected)) [ String.concat "," members ]
  in
  let a = member "a" 100 and b = member "b" 100 and c = member "c" 100 in
  let d = member "d" 100 and e = member "e" 100 and f = member "f" 100 in
  check_left "the last one goes" [ a; b; c; d; e ] [ a; b; c; d; e; f ];
  let all = [ a; b; c; d; member "e" 108 ] in
  check Alcotest.int "all that may go on" 512 (String.length (String.concat "," all));
  check_left "exactly as much as may go on" all all;
  let long = member "x" 129 in
  check_left "a long one goes first" [ a; b; c; d ] [ a; long; b; c; d ];
  check_left "128 bytes are not long" [ member "x" 128; a; b; c ] [ member "x" 128; a; b; c; d ];
  let longer = member "y" 200 in
  check_left "of the long ones the last" [ long; a; b; c ] [ long; a; longer; b; c ];
  check_left "the long ones, and then the last" [ a; b; c; d; e ] [ long; a; b; c; d; e; f ]

let test name fn = Alcotest.test_case name `Quick fn

let () =
  Alcotest.run "trace context"
    [
      ( "traceparent",
        [ test "it goes on" it_goes_on; test "it begins again" it_begins_again; test "flags" flags ] );
      ( "tracestate",
        [
          test "the state" the_state;
          test "what is allowed" what_is_allowed;
          test "how much is allowed" how_much_is_allowed;
          test "too much" too_much;
        ] );
    ]
