(** [Kirin.Schema], and [Kirin.Input] on top of it. *)

open Alcotest
module Schema = Kirin.Schema
module Input = Kirin.Input

(** {1 Helpers} *)

let error : Schema.error testable =
  testable
    (fun ppf (e : Schema.error) ->
      Fmt.pf ppf "%s %s" (match e.path with [] -> "root" | path -> String.concat "." path) (Schema.message e))
    ( = )

let decoded value = result value (Alcotest.list error)
let parse text = match Kirin.Json.parse text with Ok json -> json | Error e -> failwith (Kirin.Json.error_message e)
let decode schema text = Schema.decode schema (parse text)
let codes = function
  | Ok _ -> []
  | Error errors -> List.map (fun (e : Schema.error) -> e.code) errors

let code : Schema.code testable =
  testable (fun ppf code -> Fmt.string ppf (Schema.message { path = []; code })) ( = )

(* Whether the schema accepts the text, and with which error it does not. *)
let accepts schema (text, expected) =
  check (Alcotest.list code) text expected (codes (Schema.decode schema (`String text)))

(** {1 One declaration for every source} *)

type user = { name : string; age : int option; tags : string list }

let user =
  Schema.(
    let+ name = field "name" (string ~min_length:1 ~max_length:10 ())
    and+ age = optional_field "age" (int ~minimum:0 ())
    and+ tags = field ~default:[] "tags" (list (string ())) in
    { name; age; tags })

let user_value =
  testable
    (fun ppf u -> Fmt.pf ppf "{%s; %a; %a}" u.name Fmt.(option int) u.age Fmt.(list ~sep:comma string) u.tags)
    ( = )

let test_sources () =
  let mina = Ok { name = "민아"; age = Some 7; tags = [ "a"; "b,c" ] } in
  check (decoded user_value) "JSON" mina
    (decode (Schema.obj user) {|{"name":"민아","age":7,"tags":["a","b,c"]}|});
  check (decoded user_value) "pairs" mina
    (Schema.decode_pairs user [ ("tags", "a"); ("name", "민아"); ("_csrf", "x"); ("age", "7"); ("tags", "b,c") ]);
  check (decoded user_value) "what may be missing is missing"
    (Ok { name = "민아"; age = None; tags = [] })
    (Schema.decode_pairs user [ ("name", "민아") ]);
  check (decoded user_value) "a form with empty inputs"
    (Ok { name = "민아"; age = None; tags = [] })
    (Schema.decode_pairs user [ ("name", "민아"); ("age", ""); ("tags", "") ])

let test_all_errors () =
  let item =
    Schema.(
      let+ price = field "price" (int ~minimum:0 ())
      and+ note = optional_field "note" (string ~max_length:3 ()) in
      (price, note))
  in
  let order =
    Schema.(
      let+ id = field "id" (string ~min_length:2 ~pattern:"^[a-z]+$" ())
      and+ items = field "items" (list ~max_items:2 (obj item))
      and+ email = field "email" (string ~format:Email ()) in
      (id, items, email))
  in
  check (Alcotest.list error) "in the order of the declaration"
    [ { path = [ "id" ]; code = Too_short { min_length = 2 } };
      { path = [ "id" ]; code = Wrong_pattern { pattern = "^[a-z]+$" } };
      { path = [ "items" ]; code = Too_many_items { max_items = 2 } };
      { path = [ "items"; "0"; "price" ]; code = Too_small { minimum = `Int 0; exclusive = false } };
      { path = [ "items"; "1"; "price" ]; code = Required };
      { path = [ "items"; "1"; "note" ]; code = Too_long { max_length = 3 } };
      { path = [ "items"; "2" ]; code = Wrong_type Object };
      { path = [ "email" ]; code = Required } ]
    (match decode (Schema.obj order) {|{"items":[{"price":-1},{"note":"long"},7],"id":"A"}|} with
     | Ok _ -> []
     | Error errors -> errors)

(* The work and the memory for each error must not grow with their number. *)
let test_many_errors () =
  let schema = Schema.(list (string ())) in
  let wrong n : Yojson.Safe.t = `List (List.init n (fun _ -> `Int 1)) in
  let cost n =
    let json = wrong n in
    let before = Gc.allocated_bytes () in
    let errors = Schema.decode ~max_errors:max_int schema json in
    let words = Gc.allocated_bytes () -. before in
    check Alcotest.int "every item is an error" n (List.length (codes errors));
    words /. float_of_int n
  in
  let few = cost 1_000 and many = cost 8_000 in
  if many > 2. *. few then failf "%.0f bytes for each of 1,000 errors, %.0f for each of 8,000" few many;
  let listed n = List.length (codes (Schema.decode schema (wrong n))) in
  check Alcotest.int "all of 100" 100 (listed 100);
  check Alcotest.int "100 and the count of the rest" 101 (listed 101);
  check (option code) "the count" (Some (More_errors { omitted = 900 }))
    (List.nth_opt (codes (Schema.decode schema (wrong 1_000))) 100)

(** {1 Texts} *)

let test_length () =
  let name = Schema.string ~min_length:2 ~max_length:4 () in
  List.iter (accepts name)
    [ ("남궁민수", []);
      ("가나", []);
      ("가", [ Too_short { min_length = 2 } ]);
      ("가나다라마", [ Too_long { max_length = 4 } ]);
      ("😀😀😀😀", []);
      ("abcde", [ Too_long { max_length = 4 } ]) ];
  check (Alcotest.list code) "not UTF-8" [ Schema.Not_utf_8 ] (codes (Schema.decode name (`String "\xFF\xFF")));
  check (Alcotest.list code) "not a text" [ Schema.Wrong_type String ] (codes (decode name "12"))

let test_pattern () =
  let matches pattern = accepts (Schema.string ~pattern ()) in
  let no pattern = [ Schema.Wrong_pattern { pattern } ] in
  List.iter
    (fun (pattern, text, is_match) -> matches pattern (text, if is_match then [] else no pattern))
    [ (* the end of the text is the end, and not a line *)
      ("^[a-z]+$", "abc", true);
      ("^[a-z]+$", "abc\n", false);
      ("^[a-z]+$", "abc\nINJECTED", false);
      ("^[a-z]+$", "INJECTED\nabc", false);
      (* anywhere in the text *)
      ("[0-9]", "abc1def", true);
      ("^[0-9]", "abc1", false);
      ("admin", "not an administrator", true);
      ("^admin$", "not an administrator", false);
      (* the usual syntax *)
      ("^[0-9]{6}$", "123456", true);
      ("^[0-9]{6}$", "1234567", false);
      ("^\\d+$", "123456", true);
      ("^(12|34)", "123456", true);
      ("^(12|34)", "563412", false);
      ("^a{2,}$", "a", false);
      ("^a{2,}$", "aaaa", true);
      ("^(?:ab){1,2}c?$", "ababc", true);
      ("^(?:ab){1,2}c?$", "abababc", false);
      ("^a+?b*?$", "aab", true);
      ("^[^@\\s]+@[^@\\s]+$", "a@b", true);
      ("^[^@\\s]+@[^@\\s]+$", "a@b c", false);
      ("^\\$\\.\\/\\\\$", "$./\\", true);
      ("^[\\w.\\-]+$", "a_b.c-d", true);
      ("^[\\W]+$", "abc", false);
      ("^\\x41\\u0042\\u{43}$", "ABC", true);
      ("^$", "", true);
      ("^$", "a", false);
      ("a||b", "", true);
      ("[]", "a", false);
      ("^[^]$", "\n", true);
      ("^.$", "\n", false);
      (* a character is a character *)
      ("^.{2}$", "가나", true);
      ("^.{6}$", "가나", false);
      ("^[가-힣]{2,4}$", "남궁민수", true);
      ("^[가-힣]{2,4}$", "가", false);
      ("^[가-힣]+$", "日本", false);
      ("^[^가]$", "나", true);
      ("^😀{2}$", "😀😀", true) ];
  (* Text that makes a matcher go back and forth. *)
  let long = String.make 100_000 'a' in
  List.iter (fun pattern -> matches pattern (long ^ "b", no pattern)) [ "^(a+)+$"; "^(a|a)*$"; "^(a*)*$" ]

let test_length_guards_pattern () =
  let schema = Schema.string ~max_length:3 ~min_length:2 ~pattern:"^b" () in
  List.iter (accepts schema)
    [ ("a", [ Too_short { min_length = 2 }; Wrong_pattern { pattern = "^b" } ]);
      ("aaaa", [ Too_long { max_length = 3 } ]) ]

let test_formats () =
  let format format ~yes ~no =
    let schema = Schema.string ~format () in
    List.iter (fun text -> accepts schema (text, [])) yes;
    List.iter (fun text -> accepts schema (text, [ Wrong_format format ])) no
  in
  format Email
    ~yes:[ "test@example.com"; "first.last+tag@mail.example.co.kr"; "o'brien@example.com"; "a@xn--80ak6aa92e.xn--p1ai" ]
    ~no:
      [ "invalid-email"; "user@localhost"; "a@b..com"; "a@-b.com"; "@example.com"; "a b@example.com";
        "user@example.com\nSet-Cookie: evil=1"; "user@example.com\r"; "user@example.com\x00evil";
        "user@example.com<script>" ];
  format Uuid
    ~yes:[ "550e8400-e29b-41d4-a716-446655440000"; "550E8400-E29B-41D4-A716-446655440000" ]
    ~no:
      [ "550e8400e29b41d4a716446655440000"; "550e8400-e29b-41d4-a716-44665544000g";
        "550e8400-e29b-41d4-a716-446655440000\nINJECTED" ];
  format Http_url
    ~yes:[ "https://example.com/path"; "http://localhost:8080?a=b#c"; "https://예시.한국/길" ]
    ~no:
      [ "example.com"; "ftp://example.com"; "javascript:alert(1)"; "https://"; "https:///path"; "https://a b";
        "https://x.com\nINJECTED"; "https://x.com/\x01" ];
  format Date
    ~yes:[ "2024-12-25"; "2024-02-29"; "2000-02-29"; "2023-12-31" ]
    ~no:
      [ "2024-99-99"; "2023-02-29"; "1900-02-29"; "2024-04-31"; "2024-00-10"; "2024-10-00"; "2024-1-1";
        "24-12-25"; "2024-12-25\nINJECTED"; "2024-12-25T00:00:00Z" ];
  format Date_time
    ~yes:
      [ "2024-12-25T10:30:00Z"; "2024-12-25t10:30:00z"; "2024-12-25T10:30:00.123456+09:00";
        "2024-12-25T23:59:59-23:59"; "1998-12-31T23:59:60Z"; "1999-01-01T08:59:60+09:00" ]
    ~no:
      [ "2024-12-25T10:30:00"; "2024-13-45T99:99:99Z"; "2024-02-30T10:30:00Z"; "2024-12-25T24:00:00Z";
        "2024-12-25T10:60:00Z"; "2024-12-25T10:30:61Z"; "2024-12-25T10:30:60Z"; "2024-12-25T10:30:00.Z";
        "2024-12-25T10:30:00+0900"; "2024-12-25T10:30:00+24:00"; "2024-12-25T10:30:00+09:60";
        "2024-12-25 10:30:00Z"; "2024-12-25T10:30:00Zjunk" ];
  check (decoded Alcotest.string) "a UUID in lower case" (Ok "550e8400-e29b-41d4-a716-446655440000")
    (Schema.decode (Schema.string ~format:Uuid ()) (`String "550E8400-E29B-41D4-A716-446655440000"))

(** {1 Numbers} *)

let too_small ?(exclusive = false) minimum = Schema.Too_small { minimum; exclusive }
let too_large ?(exclusive = false) maximum = Schema.Too_large { maximum; exclusive }

let test_int () =
  let whole = Schema.int () in
  List.iter
    (fun (text, expected) -> check (decoded Alcotest.int) text (Ok expected) (decode whole text))
    [ ("42", 42); ("3.0", 3); ("1e3", 1000); ("-0.0", 0); ("4611686018427387903", max_int) ];
  List.iter
    (fun (schema, text, expected) -> check (Alcotest.list code) text expected (codes (decode schema text)))
    [ (whole, "3.5", [ Schema.Wrong_type Integer ]);
      (whole, {|"3"|}, [ Wrong_type Integer ]);
      (whole, "null", [ Wrong_type Integer ]);
      (whole, "10000000000000000000", [ too_large (`Int max_int) ]);
      (whole, "-1e30", [ too_small (`Int min_int) ]);
      (Schema.int ~minimum:0 (), "-1", [ too_small (`Int 0) ]);
      (Schema.int ~maximum:10 (), "11", [ too_large (`Int 10) ]);
      (Schema.int ~minimum:0 ~maximum:10 (), "10", []);
      (* 2^53 and the next number, which a float cannot tell from it *)
      (Schema.int ~maximum:9007199254740992 (), "9007199254740993", [ too_large (`Int 9007199254740992) ]);
      (Schema.int ~multiple_of:5 (), "15", []);
      (Schema.int ~multiple_of:5 (), "-16", [ Not_multiple_of (`Int 5) ]) ]

let test_float () =
  let any = Schema.float () in
  let number = Alcotest.float 0. in
  List.iter
    (fun (text, expected) -> check (decoded number) text (Ok expected) (decode any text))
    [ ("3.5", 3.5); ("3", 3.); ("10000000000000000000", 1e19) ];
  let refused schema json expected = check (Alcotest.list code) "" expected (codes (Schema.decode schema json)) in
  List.iter
    (fun value -> refused any (`Float value) [ Schema.Wrong_type Number ])
    [ Float.nan; Float.infinity; Float.neg_infinity ];
  refused (Schema.float ~minimum:0. ~maximum:100. ()) (`Float 100.) [];
  refused (Schema.float ~minimum:0. ~maximum:100. ()) (`Float 100.5) [ too_large (`Float 100.) ];
  refused (Schema.float ~exclusive_minimum:0. ()) (`Int 0) [ too_small ~exclusive:true (`Float 0.) ];
  refused (Schema.float ~exclusive_maximum:1. ()) (`Int 1) [ too_large ~exclusive:true (`Float 1.) ]

let test_multiple_of () =
  let amount = Schema.float ~multiple_of:0.01 () in
  let passes n = codes (Schema.decode amount (`Float n)) = [] in
  for cents = 0 to 100_000 do
    let text = Printf.sprintf "%d.%02d" (cents / 100) (cents mod 100) in
    if not (passes (float_of_string text)) then failf "%s is refused" text;
    if passes (float_of_string (text ^ "5")) then failf "%s5 is accepted" text
  done;
  List.iter
    (fun (n, expected) -> check Alcotest.bool (string_of_float n) expected (passes n))
    [ (19.99, true); (-19.99, true); (1234567890.12, true); (19.999, false); (0.001, false); (1e15, true) ]

(** {1 Values with parts} *)

let test_list () =
  let schema = Schema.(list ~min_items:1 ~max_items:3 ~unique_items:true json) in
  List.iter
    (fun (text, expected) ->
      check (Alcotest.list error) text expected (match decode schema text with Ok _ -> [] | Error e -> e))
    [ ("[1,2,3]", []);
      ("[]", [ { path = []; code = Too_few_items { min_items = 1 } } ]);
      ("[1,2,3,4]", [ { path = []; code = Too_many_items { max_items = 3 } } ]);
      ("[1,2,1.0]", [ { path = [ "2" ]; code = Duplicate_item } ]);
      ({|[{"a":1,"b":2},{"b":2,"a":1}]|}, [ { path = [ "1" ]; code = Duplicate_item } ]);
      ({|{"0":1}|}, [ { path = []; code = Wrong_type Array } ]) ];
  check (Alcotest.list code) "a value that JSON cannot print" [ Schema.Duplicate_item ]
    (codes (Schema.decode schema (`List [ `Float Float.nan; `Float Float.nan ])))

let test_missing_and_null () =
  let missing_or_null = Schema.(obj (optional_field "nick" (nullable (string ())))) in
  let nick = decoded (option (option Alcotest.string)) in
  check nick "missing" (Ok None) (decode missing_or_null "{}");
  check nick "null" (Ok (Some None)) (decode missing_or_null {|{"nick":null}|});
  check nick "there" (Ok (Some (Some "x"))) (decode missing_or_null {|{"nick":"x"}|});
  let optional = Schema.(obj (optional_field "nick" (string ()))) in
  check (Alcotest.list code) "null is not missing" [ Schema.Wrong_type String ] (codes (decode optional {|{"nick":null}|}))

type status = Draft | Published

let test_enum_and_const () =
  let status = Schema.enum [ ("draft", Draft); ("published", Published) ] in
  check Alcotest.bool "the value of the name" true (decode status {|"published"|} = Ok Published);
  check (Alcotest.list code) "another name" [ Schema.Not_in_enum [ "draft"; "published" ] ] (codes (decode status {|"x"|}));
  List.iter
    (fun (constant, text, expected) ->
      check (Alcotest.list code) text expected (codes (decode (Schema.const constant) text)))
    [ (`String "v1", {|"v1"|}, []);
      (`String "v1", {|"v2"|}, [ Schema.Not_constant (`String "v1") ]);
      (`Int 1, "1", []);
      (`Int 1, "1.0", []);
      (`Int 1, "true", [ Not_constant (`Int 1) ]);
      (`Bool true, "false", [ Not_constant (`Bool true) ]) ]

let test_names () =
  let one = Schema.(field "a" (int ())) in
  let errors schema text = match decode schema text with Ok _ -> [] | Error errors -> errors in
  check (Alcotest.list error) "ignored" [] (errors (Schema.obj one) {|{"a":1,"b":2}|});
  check (Alcotest.list error) "not ignored"
    [ { path = [ "b" ]; code = Unknown_field }; { path = [ "c" ]; code = Unknown_field } ]
    (errors (Schema.obj ~additional:false one) {|{"b":2,"a":1,"c":3}|});
  check (Alcotest.list error) "twice" [ { path = [ "a" ]; code = Repeated_field } ]
    (errors (Schema.obj one) {|{"a":1,"a":2}|});
  check (Alcotest.list error) "twice, but nobody asks" [] (errors (Schema.obj one) {|{"a":1,"b":2,"b":3}|})

type shape = Circle of float | Square of float | Nothing

let shape =
  Schema.(
    tagged "type"
      [ ("circle", let+ radius = field "radius" (float ()) in Circle radius);
        ("square", let+ side = field "side" (float ()) in Square side);
        ("nothing", return Nothing) ])

let test_tagged () =
  let errors text = match decode shape text with Ok _ -> [] | Error errors -> errors in
  check Alcotest.bool "circle" true (decode shape {|{"radius":2,"type":"circle"}|} = Ok (Circle 2.));
  check Alcotest.bool "nothing" true (decode shape {|{"type":"nothing"}|} = Ok Nothing);
  List.iter
    (fun (text, expected) -> check (Alcotest.list error) text [ expected ] (errors text))
    [ ({|{"type":"circle"}|}, { Schema.path = [ "radius" ]; code = Required });
      ({|{"radius":2}|}, { path = [ "type" ]; code = Required });
      ({|{"type":"line"}|}, { path = [ "type" ]; code = Not_in_enum [ "circle"; "square"; "nothing" ] });
      ({|{"type":1}|}, { path = [ "type" ]; code = Wrong_type String });
      ({|{"type":"circle","type":"square"}|}, { path = [ "type" ]; code = Repeated_field });
      ("[]", { path = []; code = Wrong_type Object }) ]

let test_any_of () =
  let id = Schema.(any_of [ map (fun n -> Ok (string_of_int n)) (int ()); string ~min_length:3 () ]) in
  check (decoded Alcotest.string) "the first" (Ok "7") (decode id "7");
  check (decoded Alcotest.string) "the second" (Ok "abc") (decode id {|"abc"|});
  check (decoded Alcotest.string) "none" (Error [ { path = []; code = No_match } ]) (decode id {|"ab"|});
  let both = Schema.(any_of [ map (fun _ -> Ok 1) (string ()); map (fun _ -> Ok 2) (string ()) ]) in
  check (decoded Alcotest.int) "the first of two" (Ok 1) (decode both {|"x"|})

let test_map () =
  let even = Schema.(map (fun n -> if n mod 2 = 0 then Ok (n / 2) else Error "must be even") (int ())) in
  check (decoded Alcotest.int) "converted" (Ok 2) (decode even "4");
  check (decoded Alcotest.int) "refused" (Error [ { path = []; code = Refused "must be even" } ]) (decode even "3")

(** {1 Recursion} *)

type tree = { value : int; children : tree list }

let tree =
  Schema.(
    recursive "Tree" (fun tree ->
        obj
          (let+ value = field "value" (int ())
           and+ children = field ~default:[] "children" (list tree) in
           { value; children })))

let rec values tree = tree.value :: List.concat_map values tree.children

let test_recursive () =
  check (decoded (Alcotest.list Alcotest.int)) "nested" (Ok [ 1; 2; 3 ])
    (Result.map values (decode tree {|{"value":1,"children":[{"value":2},{"value":3,"children":[]}]}|}));
  check (Alcotest.list error) "the path of an error"
    [ { path = [ "children"; "0"; "children"; "0"; "value" ]; code = Required } ]
    (match decode tree {|{"value":1,"children":[{"value":2,"children":[{}]}]}|} with Ok _ -> [] | Error e -> e)

(* The body of n nested filters that made the old validation run for minutes:
   632 bytes for n = 31. *)
let rec filter_body n =
  if n = 0 then {|{"op":"and"}|} else Printf.sprintf {|{"op":"and","left":%s}|} (filter_body (n - 1))

let test_nested_unions () =
  let reads = ref 0 in
  let too_many = 10_000 in
  (* Both branches read all of "left" before "op" can tell them apart. *)
  let filter ops =
    Schema.(
      recursive "Filter" (fun filter ->
          let node op =
            obj
              (let+ depth = optional_field "left" filter
               and+ () =
                 field "op"
                   (map
                      (fun found ->
                        incr reads;
                        if !reads > too_many then failwith "the work doubles with each level";
                        if found = op then Ok () else Error "another operator")
                      (string ()))
               in
               1 + Option.value depth ~default:0)
          in
          any_of (List.map node ops)))
  in
  let depth = 31 in
  let body = filter_body depth in
  check Alcotest.int "the body has 632 bytes" 632 (String.length body);
  let work ops body =
    reads := 0;
    let answer = decode (filter ops) body in
    (answer, !reads)
  in
  let answer, reads = work [ "or"; "and" ] body in
  check (decoded Alcotest.int) "accepted" (Ok (depth + 1)) answer;
  check Alcotest.int "each operator is read once for each branch" (2 * (depth + 1)) reads;
  let answer, reads = work [ "or"; "xor"; "nor" ] body in
  check (decoded Alcotest.int) "refused" (Error [ { path = []; code = No_match } ]) answer;
  check Alcotest.bool "with no more work" true (reads <= 3 * (depth + 1))

(** {1 Texts of a form} *)

let test_conversions () =
  let read schema texts =
    codes (Schema.decode_pairs (Schema.field "x" schema) (List.map (fun text -> ("x", text)) texts))
  in
  let value testable schema text expected =
    check (decoded testable) text (Ok expected) (Schema.decode_pairs (Schema.field "x" schema) [ ("x", text) ])
  in
  value Alcotest.int (Schema.int ()) "-007" (-7);
  value (Alcotest.float 0.) (Schema.float ()) "1e3" 1000.;
  value (Alcotest.float 0.) (Schema.float ()) ".5" 0.5;
  value Alcotest.bool Schema.bool "on" true;
  value Alcotest.bool Schema.bool "False" false;
  value Alcotest.int Schema.(map (fun n -> Ok (n + 1)) (int ())) "5" 6;
  value (option Alcotest.int) Schema.(nullable (int ())) "" None;
  value (option Alcotest.int) Schema.(nullable (int ())) "5" (Some 5);
  value Alcotest.int Schema.(enum [ ("one", 1) ]) "one" 1;
  value Alcotest.unit (Schema.const (`Int 1)) "1" ();
  value Alcotest.string (Schema.any_of [ Schema.(map (fun _ -> Ok "number") (int ())); Schema.string () ]) "5" "number";
  value (Alcotest.list Alcotest.int) Schema.(list (int ())) "5" [ 5 ];
  value (Alcotest.float 0.) (Schema.(map (function Circle r -> Ok r | Square _ | Nothing -> Error "") shape))
    {|{"type":"circle","radius":2}|} 2.;
  let wrong label schema texts expected = check (Alcotest.list code) label expected (read schema texts) in
  List.iter
    (fun text -> wrong text (Schema.int ()) [ text ] [ Schema.Wrong_type Integer ])
    [ "0x10"; "1_000"; "+5"; " 5"; "5 "; "5.0"; "1e3"; ""; "-"; "五" ];
  List.iter
    (fun text -> wrong text (Schema.float ()) [ text ] [ Schema.Wrong_type Number ])
    [ "0x1p3"; "1_0.5"; "nan"; "inf"; "5."; "1e999"; "" ];
  wrong "yes?" Schema.bool [ "yes?" ] [ Schema.Wrong_type Boolean ];
  wrong "too large" (Schema.int ()) [ "10000000000000000000" ] [ too_large (`Int max_int) ];
  wrong "twice" (Schema.int ()) [ "1"; "2" ] [ Repeated_field ];
  wrong "missing" (Schema.int ()) [] [ Required ];
  wrong "missing list" Schema.(list (int ())) [] [ Required ];
  wrong "not JSON" Schema.json [ "{" ] [ Not_json { offset = 1; reason = Unexpected_end } ];
  (* A list inside a list is JSON text. Otherwise the text could be read as a
     list of itself for ever. *)
  let nested =
    Schema.(
      recursive "Nested" (fun nested ->
          any_of [ map (fun n -> Ok [ n ]) (int ()); map (fun lists -> Ok (List.concat lists)) (list nested) ]))
  in
  value (Alcotest.list Alcotest.int) nested "[1,[2,[3]]]" [ 1; 2; 3 ];
  wrong "neither number nor list" nested [ "abc" ] [ No_match ]

let test_error_index () =
  check (decoded (Alcotest.list Alcotest.int)) "the position of the value"
    (Error [ { path = [ "id"; "1" ]; code = Wrong_type Integer } ])
    (Schema.decode_pairs Schema.(field "id" (list (int ()))) [ ("id", "1"); ("id", "x"); ("id", "3") ])

(** {1 Files} *)

let file name content : Kirin.Multipart.file = { filename = name; content_type = Some "image/png"; content }

let file_value =
  testable (fun ppf (f : Kirin.Multipart.file) -> Fmt.pf ppf "%s %a %S" f.filename Fmt.(option string) f.content_type f.content) ( = )

type album = {
  title : string;
  cover : Kirin.Multipart.file;
  back : Kirin.Multipart.file option;
  photos : Kirin.Multipart.file list;
  width : int option;
}

let album =
  Schema.(
    let+ title = field "title" (string ())
    and+ cover = field "cover" file
    and+ back = optional_field "back" file
    and+ photos = field ~default:[] "photos" (list ~max_items:2 ~unique_items:true file)
    and+ width = optional_field "size" (obj (field "width" (int ()))) in
    { title; cover; back; photos; width })

let test_files () =
  let a = file "a.png" "\xffA" and b = file "b.png" "B" in
  let decode files pairs = Schema.decode_pairs ~files album pairs in
  let accepted label files pairs expected =
    match decode files pairs with
    | Error errors -> failf "%s: %s" label (Yojson.Safe.to_string (Schema.errors_to_json errors))
    | Ok { title; cover; back; photos; width } ->
      let title', cover', back', photos', width' = expected in
      check Alcotest.string (label ^ ": title") title' title;
      check file_value (label ^ ": cover") cover' cover;
      check (option file_value) (label ^ ": back") back' back;
      check (Alcotest.list file_value) (label ^ ": photos") photos' photos;
      check (option Alcotest.int) (label ^ ": width") width' width
  in
  accepted "texts and files" [ ("photos", b); ("cover", a); ("photos", a); ("other", a) ]
    [ ("title", "x"); ("size", {|{"width":3}|}) ]
    ("x", a, None, [ b; a ], Some 3);
  accepted "JSON that a script sends as a file"
    [ ("size", { filename = "blob"; content_type = Some "application/json"; content = {|{"width":4}|} }); ("cover", b); ("back", b) ]
    [ ("title", "x") ]
    ("x", b, Some b, [], Some 4);
  let refused label files pairs expected =
    check (Alcotest.list error) label expected (match decode files pairs with Ok _ -> [] | Error errors -> errors)
  in
  refused "no file" [] [ ("title", "x") ] [ { path = [ "cover" ]; code = Required } ];
  refused "the name of a file, as a form without files sends it" [] [ ("title", "x"); ("cover", "a.png") ]
    [ { path = [ "cover" ]; code = Not_a_file } ];
  refused "a file for a text" [ ("title", a); ("cover", a) ] [] [ { path = [ "title" ]; code = Wrong_type String } ];
  refused "two files for one" [ ("cover", a); ("cover", b) ] [ ("title", "x") ]
    [ { path = [ "cover" ]; code = Repeated_field } ];
  refused "a file and a text for one" [ ("cover", a) ] [ ("title", "x"); ("cover", "a.png") ]
    [ { path = [ "cover" ]; code = Repeated_field } ];
  refused "the rules of a list" [ ("cover", a); ("photos", a); ("photos", b); ("photos", a) ] [ ("title", "x") ]
    [ { path = [ "photos" ]; code = Too_many_items { max_items = 2 } }; { path = [ "photos"; "2" ]; code = Duplicate_item } ];
  refused "a file that is not JSON" [ ("cover", a); ("size", a) ] [ ("title", "x") ]
    [ { path = [ "size" ]; code = Not_json (Result.get_error (Kirin.Json.parse a.content)) } ];
  check (Alcotest.list code) "JSON has no files" [ Schema.Not_a_file ] (codes (Schema.decode Schema.file (`String "a.png")))

(** {1 Wrong declarations} *)

let test_wrong_declarations () =
  List.iter
    (fun (label, declare) ->
      match declare () with
      | () -> failf "%s: accepted" label
      | exception Invalid_argument _ -> ())
    Schema.
      [ ("a broken pattern", fun () -> ignore (string ~pattern:"[" ()));
        ("a pattern with look-ahead", fun () -> ignore (string ~pattern:"^(?=.*[0-9])" ()));
        ("a pattern with a word boundary", fun () -> ignore (string ~pattern:"\\bfoo\\b" ()));
        ("a huge pattern", fun () -> ignore (string ~pattern:"(a{1000}){1000}" ()));
        ("multiples of 0", fun () -> ignore (int ~multiple_of:0 ()));
        ("multiples of nan", fun () -> ignore (float ~multiple_of:Float.nan ()));
        ("no names", fun () -> ignore (enum []));
        ("a name twice", fun () -> ignore (enum [ ("a", 1); ("a", 2) ]));
        ("no branches", fun () -> ignore (any_of []));
        ("a field twice", fun () -> ignore (( and+ ) (field "a" bool) (field "a" bool)));
        ("the tag is a field", fun () -> ignore (tagged "type" [ ("a", field "type" bool) ]));
        ("itself without a field", fun () -> ignore (recursive "R" (fun r -> any_of [ bool; r ])));
        ("a name for a reference", fun () -> ignore (recursive "a/b" (fun _ -> bool)));
        ( "two recursive schemas with one name",
          fun () ->
            let one () = recursive "Same" (fun same -> map (fun _ -> Ok ()) (list same)) in
            ignore (json_schema (any_of [ one (); one () ])) ) ]

(** {1 Documents} *)

let json = testable (Yojson.Safe.pretty_print ~std:false) ( = )

let test_json_schema () =
  let product =
    Schema.(
      let+ name = field "name" (string ~min_length:1 ~max_length:100 ~pattern:"^[^<]*$" ~format:Uuid ())
      and+ price = field "price" (float ~exclusive_minimum:0. ~multiple_of:0.5 ())
      and+ status = field ~default:Draft "status" (enum [ ("draft", Draft); ("published", Published) ])
      and+ size = optional_field "size" (nullable (int ~minimum:1 ~maximum:9 ~multiple_of:2 ()))
      and+ extra = optional_field "extra" (map Result.ok json)
      and+ ids = field "ids" (any_of [ map (fun _ -> Ok []) bool; list ~min_items:1 ~unique_items:true (const (`Int 1)) ]) in
      (name, price, status, size, extra, ids))
  in
  check json "an object"
    (parse
       {|{"type":"object","properties":{
           "name":{"type":"string","maxLength":100,"minLength":1,"pattern":"^[^<]*$","format":"uuid"},
           "price":{"type":"number","exclusiveMinimum":0.0,"multipleOf":0.5},
           "status":{"type":"string","enum":["draft","published"]},
           "size":{"anyOf":[{"type":"integer","minimum":1,"maximum":9,"multipleOf":2},{"type":"null"}]},
           "extra":{},
           "ids":{"anyOf":[{"type":"boolean"},{"type":"array","items":{"const":1},"minItems":1,"uniqueItems":true}]}},
         "required":["name","price","ids"],"additionalProperties":false}|})
    (Schema.json_schema (Schema.obj ~additional:false product));
  check json "a union with a tag"
    (parse
       {|{"oneOf":[
           {"type":"object","properties":{"type":{"const":"circle"},"radius":{"type":"number"}},"required":["type","radius"]},
           {"type":"object","properties":{"type":{"const":"square"},"side":{"type":"number"}},"required":["type","side"]},
           {"type":"object","properties":{"type":{"const":"nothing"}},"required":["type"]}]}|})
    (Schema.json_schema shape);
  check json "a recursive schema"
    (parse
       {|{"type":"array","items":{"$ref":"#/$defs/Tree"},
          "$defs":{"Tree":{"type":"object",
            "properties":{"value":{"type":"integer"},"children":{"type":"array","items":{"$ref":"#/$defs/Tree"}}},
            "required":["value"]}}}|})
    (Schema.json_schema (Schema.list tree));
  check json "a file" (parse {|{"contentMediaType":"application/octet-stream"}|}) (Schema.json_schema Schema.file)

let test_errors_to_json () =
  check json "the shape"
    (parse
       {|{"errors":[{"path":"items.0.price","message":"must be greater than 0.0","code":"number_too_small"},
                    {"path":"root","message":"must be an object","code":"type_error"}]}|})
    (Schema.errors_to_json
       [ { path = [ "items"; "0"; "price" ]; code = too_small ~exclusive:true (`Float 0.) };
         { path = []; code = Wrong_type Object } ])

(** {1 Requests} *)

let urlencoded = "application/x-www-form-urlencoded"

let request ?(target = "/") ?content_type body =
  let headers = match content_type with Some value -> [ ("Content-Type", value) ] | None -> [] in
  Kirin.Request.make `POST target ~headers ~body

let answer response =
  let body = match Kirin.Response.body response with Kirin.Response.String body -> body | _ -> fail "not a text" in
  (Http.Status.to_int (Kirin.Response.status response), body)

let test_requests () =
  let hello user _req = Kirin.text ("hello " ^ user.name) in
  let from_json = Kirin.validated (Schema.obj user) hello in
  let from_query = Kirin.validated_query user hello in
  let from_form = Kirin.validated_form user hello in
  let same = check (pair Alcotest.int Alcotest.string) in
  same "JSON" (200, "hello Ann") (answer (from_json (request {|{"name":"Ann"}|})));
  same "query" (200, "hello Ann") (answer (from_query (request ~target:"/?name=Ann&age=3" "")));
  same "form" (200, "hello Ann") (answer (from_form (request ~content_type:urlencoded "name=Ann&age=")));
  same "form with a charset" (200, "hello Ann")
    (answer (from_form (request ~content_type:"Application/X-WWW-Form-Urlencoded; charset=UTF-8" "name=Ann")));
  same "a missing parameter"
    (400, {|{"errors":[{"path":"name","message":"is required","code":"required_field"}]}|})
    (answer (from_query (request ~target:"/?age=3" "")));
  same "not JSON"
    (400, {|{"errors":[{"path":"root","message":"must be JSON: byte 8: unexpected 'N'","code":"parse_error"}]}|})
    (answer (from_json (request {|{"name":NaN}|})));
  same "too many fields"
    (413, {|{"errors":[{"path":"root","message":"more than 1000 fields","code":"too_many_fields"}]}|})
    (answer (from_form (request ~content_type:urlencoded (String.concat "&" (List.init 1001 (fun _ -> "a"))))));
  List.iter
    (fun content_type ->
      same "not a form"
        ( 415,
          {|{"errors":[{"path":"root","message":"the Content-Type is neither application/x-www-form-urlencoded nor multipart/form-data","code":"not_a_form"}]}|} )
        (answer (from_form (request ?content_type "name=Ann"))))
    [ None; Some "application/json"; Some "application/x-www-form-urlencoded2"; Some "" ]

let test_uploads () =
  let show { title; cover; _ } _req = Kirin.text (Printf.sprintf "%s: %s, %S" title cover.filename cover.content) in
  let upload = Kirin.validated_form album show in
  let send body = answer (upload (request ~content_type:"multipart/form-data; boundary=B" body)) in
  let same = check (pair Alcotest.int Alcotest.string) in
  let title = "--B\r\nContent-Disposition: form-data; name=title\r\n\r\nx\r\n" in
  let cover = "--B\r\nContent-Disposition: form-data; name=cover; filename=a.png\r\n\r\n\xff\r\n" in
  same "a form with a file" (200, {|x: a.png, "\255"|}) (send (title ^ cover ^ "--B--\r\n"));
  same "without the file"
    (400, {|{"errors":[{"path":"cover","message":"is required","code":"required_field"}]}|})
    (send (title ^ "--B--\r\n"));
  same "text for the file"
    (400, {|{"errors":[{"path":"cover","message":"must be a file","code":"not_a_file"}]}|})
    (answer (upload (request ~content_type:urlencoded "title=x&cover=a.png")));
  same "cut off"
    (400, {|{"errors":[{"path":"root","message":"the body ends before its closing delimiter","code":"cut_off"}]}|})
    (send (title ^ cover));
  let name_and_path error =
    match Input.to_json (Bad_upload error) with
    | `Assoc [ ("errors", `List [ `Assoc [ ("path", `String path); ("message", _); ("code", `String name) ] ]) ] -> (name, path)
    | _ -> fail "not the shape of an error"
  in
  List.iter
    (fun (error, expected) ->
      check (pair Alcotest.string Alcotest.string) (Kirin.Multipart.error_message error) expected (name_and_path error);
      check Alcotest.bool "the status" true (Input.status (Bad_upload error) = Kirin.Multipart.status error))
    [ (Kirin.Multipart.Not_multipart, ("not_multipart", "root"));
      (Bad_boundary, ("bad_boundary", "root"));
      (Too_many_parts { max_parts = 1 }, ("too_many_parts", "root"));
      (Header_too_large { max_header_bytes = 1 }, ("header_too_large", "root"));
      (Field_too_large { name = "title"; max_field_bytes = 1 }, ("field_too_large", "title"));
      (Cut_off, ("cut_off", "root"));
      (Malformed_part, ("malformed_part", "root"));
      (Unreadable (Too_large { limit = 1 }), ("too_large", "root"));
      (Unreadable Cut_short, ("cut_short", "root"));
      (Unreadable Bad_chunk, ("bad_chunk", "root"));
      (Unreadable Timed_out, ("timed_out", "root")) ]

(* Whatever kind of input a handler takes, a body that is too long or does not
   arrive gets an answer of the same shape. *)
let test_unreadable_body () =
  let limits = { Kirin_http.Limits.default with body_size = 20 } in
  let ok _ _req = Kirin.text "ok" in
  let handlers =
    [ ("application/json", Kirin.validated (Schema.obj user) ok);
      (urlencoded, Kirin.validated_form user ok);
      ("multipart/form-data; boundary=B", Kirin.validated_form user ok) ]
  in
  let answers what ~length ~body ~status answer =
    List.iter
      (fun (content_type, handler) ->
        Test_client.with_client ~limits (fun ~sleep:_ request -> handler (Kirin.Request.of_connection request))
        @@ fun c ->
        Test_client.send c
          (Printf.sprintf "POST / HTTP/1.1\r\nHost: a\r\nContent-Type: %s\r\nContent-Length: %d\r\n\r\n%s"
             content_type length body);
        ignore (Test_client.await_closed c);
        let received = Test_client.received c in
        let is_there =
          String.starts_with ~prefix:(Printf.sprintf "HTTP/1.1 %d " status) received
          && String.ends_with ~suffix:("\r\n\r\n" ^ answer) received
        in
        if not is_there then failf "%s, %s: %S" what content_type received)
      handlers
  in
  answers "too long" ~length:21 ~body:(String.make 21 'x') ~status:413
    {|{"errors":[{"path":"root","message":"the body is longer than 20 bytes","code":"too_large"}]}|};
  answers "the client stops sending" ~length:20 ~body:"x" ~status:408
    {|{"errors":[{"path":"root","message":"the client stopped sending the body","code":"timed_out"}]}|}

let () =
  let quick name test = test_case name `Quick test in
  run "Schema"
    [ ( "sources",
        [ quick "one declaration for JSON and forms" test_sources;
          quick "all errors with their paths" test_all_errors;
          quick "many errors" test_many_errors ] );
      ( "texts",
        [ quick "length in characters" test_length;
          quick "pattern" test_pattern;
          quick "max_length before pattern" test_length_guards_pattern;
          quick "formats" test_formats ] );
      ( "numbers",
        [ quick "int" test_int; quick "float" test_float; quick "multiple_of with decimal steps" test_multiple_of ] );
      ( "parts",
        [ quick "list" test_list;
          quick "missing and null" test_missing_and_null;
          quick "enum and const" test_enum_and_const;
          quick "unknown and repeated names" test_names;
          quick "tagged" test_tagged;
          quick "any_of" test_any_of;
          quick "map" test_map;
          quick "recursive" test_recursive;
          quick "nested unions read each value once" test_nested_unions ] );
      ( "forms",
        [ quick "conversions" test_conversions;
          quick "the position in a repeated name" test_error_index;
          quick "files" test_files ] );
      ("declarations", [ quick "wrong ones raise" test_wrong_declarations ]);
      ( "documents",
        [ quick "JSON Schema" test_json_schema; quick "errors as JSON" test_errors_to_json ] );
      ( "requests",
        [ quick "validated, validated_query, validated_form" test_requests;
          quick "uploads" test_uploads;
          quick "a body that cannot be read" test_unreadable_body ] ) ]
