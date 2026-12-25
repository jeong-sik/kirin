(** [Kirin.Json]: JSON text as RFC 8259 defines it, and nothing else. *)

open Alcotest

let json : Yojson.Safe.t testable = testable Yojson.Safe.pp Yojson.Safe.equal

let error : Kirin.Json.error testable =
  testable (fun ppf e -> Fmt.string ppf (Kirin.Json.error_message e)) ( = )

let parsed = result json error

let request body =
  let peer = `Tcp (Eio.Net.Ipaddr.V4.loopback, 0) in
  let raw = Http.Request.make ~meth:`POST "/" in
  Kirin.Request.make ~peer ~raw ~body_source:(Eio.Buf_read.of_string body)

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

let () =
  run "Json"
    [ ( "parse",
        [ test_case "values" `Quick test_accepts;
          test_case "errors" `Quick test_refuses;
          test_case "nesting limit" `Quick test_nesting_limit;
          test_case "error message" `Quick test_error_message;
          QCheck_alcotest.to_alcotest printed_json_parses_back;
          QCheck_alcotest.to_alcotest any_text_is_answered ] );
      ("Request.json_body", [ test_case "strict and limited" `Quick test_request_body ]) ]
