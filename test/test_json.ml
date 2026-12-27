(** [Kirin.Json]: JSON text as RFC 8259 defines it, and nothing else, and how a value becomes one. *)

open Alcotest

let json : Yojson.Safe.t testable = testable Yojson.Safe.pp Yojson.Safe.equal

let error : Kirin.Json.error testable =
  testable (fun ppf e -> Fmt.string ppf (Kirin.Json.error_message e)) ( = )

let parsed = result json error

let request body = Kirin.Request.make `POST "/" ~body

let test_accepts () =
  List.iter
    (fun (text, value) -> check parsed text (Ok value) (Kirin.Json.parse text))
    [ ("null", `Null);
      (" \t\r\n true ", `Bool true);
      ("0", `Int 0);
      ("-0", `Int 0);
      ("4611686018427387903", `Int max_int);
      ("-4611686018427387904", `Int min_int);
      ("4611686018427387904", `Intlit "4611686018427387904");
      ("1.0", `Float 1.);
      ("-1.5e+3", `Float (-1500.));
      ("1E2", `Float 100.);
      ("1e-400", `Float 0.);
      ({|""|}, `String "");
      ({|"\"\\\/\b\f\n\r\t"|}, `String "\"\\/\b\012\n\r\t");
      ({|"\u0041\uac00\ud83d\ude00\u0000"|}, `String "A가😀\000");
      ("\"가\127\"", `String "가\127");
      ("[]", `List []);
      ("[ 1 , [ 2 ] ]", `List [ `Int 1; `List [ `Int 2 ] ]);
      ("{}", `Assoc []);
      ( {|{"a":1, "b" : [null], "a":2}|},
        `Assoc [ ("a", `Int 1); ("b", `List [ `Null ]); ("a", `Int 2) ] )
    ]

let test_refuses () =
  let open Kirin.Json in
  List.iter
    (fun (text, offset, reason) ->
      check parsed text (Error { offset; reason }) (parse text))
    [ ("", 0, Unexpected_end);
      ("  ", 2, Unexpected_end);
      ("[1", 2, Unexpected_end);
      ({|{"a"|}, 4, Unexpected_end);
      ({|"abc|}, 4, Unexpected_end);
      ({|"\|}, 2, Unexpected_end);
      ({|"\u12|}, 5, Unexpected_end);
      ({|"\ud83d|}, 7, Unexpected_end);
      ("-", 1, Unexpected_end);
      ("tru", 3, Unexpected_end);
      (* What Yojson adds to JSON. *)
      ("NaN", 0, Unexpected_character 'N');
      ("Infinity", 0, Unexpected_character 'I');
      ("-Infinity", 1, Unexpected_character 'I');
      ("/* c */ 1", 0, Unexpected_character '/');
      ("1 // c", 2, Unexpected_character '/');
      (* Other almost-JSON. *)
      ("01", 1, Unexpected_character '1');
      ("+1", 0, Unexpected_character '+');
      ("1.", 2, Unexpected_end);
      (".5", 0, Unexpected_character '.');
      ("1e", 2, Unexpected_end);
      ("0x10", 1, Unexpected_character 'x');
      ("1_000", 1, Unexpected_character '_');
      ("[1,]", 3, Unexpected_character ']');
      ("[1 2]", 3, Unexpected_character '2');
      ("{a:1}", 1, Unexpected_character 'a');
      ({|{"a":1,}|}, 7, Unexpected_character '}');
      ("'a'", 0, Unexpected_character '\'');
      ("1 2", 2, Unexpected_character '2');
      ("\xEF\xBB\xBF1", 0, Unexpected_character '\xEF');
      ("\"a\nb\"", 2, Unexpected_character '\n');
      ("\"a\000b\"", 2, Unexpected_character '\000');
      ({|"\x41"|}, 1, Invalid_escape);
      ({|"\u12G4"|}, 5, Unexpected_character 'G');
      ({|"a\ud83d"|}, 2, Invalid_escape);
      ({|"\ud83d\n"|}, 1, Invalid_escape);
      ({|"\ud83d\u0041"|}, 1, Invalid_escape);
      ({|"\ude00"|}, 1, Invalid_escape);
      ("\"a\xFFb\"", 2, Invalid_utf8);
      ("\"\xED\xA0\x80\"", 1, Invalid_utf8);
      ("[1e400]", 1, Number_out_of_range);
      ("-1e400", 0, Number_out_of_range)
    ]

let nested depth = String.make depth '[' ^ String.make depth ']'

let test_nesting_limit () =
  let refused = Error { Kirin.Json.offset = 128; reason = Too_deep { max_depth = 128 } } in
  check bool "128 deep passes" true (Result.is_ok (Kirin.Json.parse (nested 128)));
  check parsed "129 deep fails" refused (Kirin.Json.parse (nested 129));
  (* The text has no closing brackets: an answer about its end would mean that
     all of it was read first. *)
  check parsed "stops at the first bracket too many" refused
    (Kirin.Json.parse (String.make 1_000_000 '['));
  check parsed "objects count too"
    (Error { offset = 5; reason = Too_deep { max_depth = 1 } })
    (Kirin.Json.parse ~max_depth:1 {|{"a":{}}|});
  check parsed "siblings do not add up"
    (Ok (`List [ `List []; `List []; `Assoc [] ]))
    (Kirin.Json.parse ~max_depth:2 "[[],[],{}]")

let test_error_message () =
  let message text =
    match Kirin.Json.parse text with
    | Ok _ -> fail (text ^ " was accepted")
    | Error e -> Kirin.Json.error_message e
  in
  check string "position and character" "byte 7: unexpected '}'" (message {|{"a":1,}|});
  check string "end" "byte 1: the text ends too early" (message "[")

let test_request_body () =
  let body text = Kirin.Request.json_body (request text) in
  check parsed "JSON" (Ok (`Assoc [ ("price", `Int 1) ])) (body {|{"price":1}|});
  List.iter
    (fun text -> check bool text true (Result.is_error (body text)))
    [ {|{"price":NaN}|}; {|{"qty":Infinity}|}; {|{"a":1} // c|}; nested 1000; "" ]

let gen_json =
  let open QCheck.Gen in
  let text = string_size ~gen:(map Char.chr (int_range 0 127)) (int_bound 8) in
  let scalar =
    oneof
      [ return `Null;
        map (fun b -> `Bool b) bool;
        map (fun i -> `Int i) int;
        map (fun f -> `Float f) (map (fun f -> if Float.is_finite f then f else 0.5) float);
        map (fun s -> `String s) text ]
  in
  let rec value depth =
    if depth = 0 then scalar
    else
      oneof
        [ scalar;
          map (fun items -> `List items) (list_size (int_bound 4) (value (depth - 1)));
          map (fun fields -> `Assoc fields)
            (list_size (int_bound 4) (pair text (value (depth - 1)))) ]
  in
  value 4

let printed_json_parses_back =
  QCheck.Test.make ~name:"parse (print value) = value" ~count:2000
    (QCheck.make ~print:Yojson.Safe.to_string gen_json)
    (fun value -> Kirin.Json.parse (Yojson.Safe.to_string value) = Ok value)

(* Bytes close to JSON reach more of the parser than any bytes would. *)
let any_text_is_answered =
  let alphabet = "[]{}\",:\\u0d8e-.+1tn \xEA\xB0\x80\n" in
  let byte = QCheck.Gen.(map (String.get alphabet) (int_bound (String.length alphabet - 1))) in
  QCheck.Test.make ~name:"any bytes give a value that prints, or an error" ~count:5000
    (QCheck.make ~print:(Printf.sprintf "%S") (QCheck.Gen.string_size ~gen:byte (QCheck.Gen.int_bound 12)))
    (fun text ->
      match Kirin.Json.parse text with
      | Error { offset; _ } -> offset >= 0 && offset <= String.length text
      | Ok value -> Kirin.Json.parse (Yojson.Safe.to_string value) = Ok value)

(* {1 Writing} *)

(* Both ways to write a value, on texts of any language and with what they have to escape. *)
let gen_any_json =
  let open QCheck.Gen in
  let piece =
    oneof
      (List.map return
         [ "<"; ">"; "&"; "</script>"; "<!--"; "\""; "\\"; "\n"; "\r"; "\000"; "\127"; "a"; "é"; "가";
           "\u{2028}"; "\u{2029}"; "\u{FFFF}"; "\u{10000}"; "\u{1F3C0}"; "\u{10FFFF}" ])
  in
  let text = map (String.concat "") (list_size (int_bound 5) piece) in
  map2
    (fun value texts : Yojson.Safe.t ->
      `List [ value; `Assoc (List.map (fun (name, text) -> (name, `String text)) texts) ])
    gen_json
    (list_size (int_bound 4) (pair text text))

let writes_json ~name write is_fine =
  QCheck.Test.make ~name ~count:5000
    (QCheck.make ~print:Yojson.Safe.to_string gen_any_json)
    (fun value ->
      let text = write value in
      Kirin.Json.parse text = Ok value && is_fine text)

let for_script_is_harmless =
  let line_ends = Str.regexp "\u{2028}\\|\u{2029}" in
  writes_json ~name:"for_script is the value, and has nothing that a browser looks for"
    Kirin.Json.for_script (fun text ->
      (not (String.exists (function '<' | '>' | '&' -> true | _ -> false) text))
      && match Str.search_forward line_ends text 0 with
         | (_ : int) -> false
         | exception Not_found -> true)

let for_header_is_ascii =
  writes_json ~name:"for_header is the value, in printable ASCII" Kirin.Json.for_header
    (String.for_all (fun c -> c >= ' ' && c <= '~'))

let test_writing () =
  let value : Yojson.Safe.t = `Assoc [ ("가", `String "</script>&\u{2028}\u{1F3C0}") ] in
  check string "for a script" {|{"가":"\u003c/script\u003e\u0026\u2028🏀"}|} (Kirin.Json.for_script value);
  check string "for a header field" {|{"\uac00":"</script>&\u2028\ud83c\udfc0"}|}
    (Kirin.Json.for_header value);
  check string "what is not UTF-8" {|"a\ufffdb"|} (Kirin.Json.for_header (`String "a\xFFb"));
  check string "in a script too" "\"a\u{FFFD}b\"" (Kirin.Json.for_script (`String "a\xFFb"))

let () =
  run "Json"
    [ ( "parse",
        [ test_case "values" `Quick test_accepts;
          test_case "errors" `Quick test_refuses;
          test_case "nesting limit" `Quick test_nesting_limit;
          test_case "error message" `Quick test_error_message;
          QCheck_alcotest.to_alcotest printed_json_parses_back;
          QCheck_alcotest.to_alcotest any_text_is_answered ] );
      ( "writing",
        [ test_case "for scripts and header fields" `Quick test_writing;
          QCheck_alcotest.to_alcotest for_script_is_harmless;
          QCheck_alcotest.to_alcotest for_header_is_ascii ] );
      ("Request.json_body", [ test_case "strict and limited" `Quick test_request_body ]) ]
