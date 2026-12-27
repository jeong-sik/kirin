(** [Kirin.Schema], and [Kirin.Input] on top of it. *)

open Alcotest
module Schema = Kirin.Schema
module Error = Schema.Error
module Input = Kirin.Input

(** {1 Helpers} *)

let error : Error.t testable =
  testable
    (fun ppf (e : Error.t) ->
      Fmt.pf ppf "%s %s" (match e.path with [] -> "root" | path -> String.concat "." path) (Error.message e))
    ( = )

let decoded value = result value (Alcotest.list error)
let parse text = match Kirin.Json.parse text with Ok json -> json | Error e -> failwith (Kirin.Json.error_message e)
let decode schema text = Schema.decode schema (parse text)
let codes = function
  | Ok _ -> []
  | Error errors -> List.map (fun (e : Error.t) -> e.code) errors

let code : Error.code testable =
  testable (fun ppf code -> Fmt.string ppf (Error.message { path = []; code })) ( = )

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
      and+ email = field "email" (string ~format:`Email ()) in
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
    (List.nth_opt (codes (Schema.decode schema (wrong 1_000))) 100);
  List.iter
    (fun max_errors ->
      check (Alcotest.list code) "only the count" [ More_errors { omitted = 3 } ]
        (codes (Schema.decode ~max_errors schema (wrong 3))))
    [ 0; -1 ]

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
  check (Alcotest.list code) "not UTF-8" [ Error.Not_utf_8 ] (codes (Schema.decode name (`String "\xFF\xFF")));
  check (Alcotest.list code) "not a text" [ Error.Wrong_type String ] (codes (decode name "12"))

let test_pattern () =
  let matches pattern = accepts (Schema.string ~pattern ()) in
  let no pattern = [ Error.Wrong_pattern { pattern } ] in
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
  format `Email
    ~yes:[ "test@example.com"; "first.last+tag@mail.example.co.kr"; "o'brien@example.com"; "a@xn--80ak6aa92e.xn--p1ai" ]
    ~no:
      [ "invalid-email"; "user@localhost"; "a@b..com"; "a@-b.com"; "@example.com"; "a b@example.com";
        "user@example.com\nSet-Cookie: evil=1"; "user@example.com\r"; "user@example.com\x00evil";
        "user@example.com<script>" ];
  format `Uuid
    ~yes:[ "550e8400-e29b-41d4-a716-446655440000"; "550E8400-E29B-41D4-A716-446655440000" ]
    ~no:
      [ "550e8400e29b41d4a716446655440000"; "550e8400-e29b-41d4-a716-44665544000g";
        "550e8400-e29b-41d4-a716-446655440000\nINJECTED" ];
  format `Http_url
    ~yes:
      [ "https://example.com/path"; "http://localhost:8080?a=b#c"; "https://예시.한국/길"; "HTTPS://Example.com";
        "http://127.0.0.1:0/"; "http://a:65535/"; "http://[2001:db8::1]:8080/x@y:z" ]
    ~no:
      [ "example.com"; "ftp://example.com"; "javascript:alert(1)"; "https://"; "https:///path"; "https://a b";
        "https://x.com\nINJECTED"; "https://x.com/\x01"; " https://x.com"; "https://:80/"; "http://x.com:abc/path";
        "http://x.com:65536/"; "http://x.com:99999999/"; "http://%zz/"; "http://[::1"; "http://x.com\\y";
        "https://bank.example@other.example/"; "https://name:password@x.com/" ];
  format `Date
    ~yes:[ "2024-12-25"; "2024-02-29"; "2000-02-29"; "2023-12-31" ]
    ~no:
      [ "2024-99-99"; "2023-02-29"; "1900-02-29"; "2024-04-31"; "2024-00-10"; "2024-10-00"; "2024-1-1";
        "24-12-25"; "2024-12-25\nINJECTED"; "2024-12-25T00:00:00Z" ];
  format `Date_time
    ~yes:
      [ "2024-12-25T10:30:00Z"; "2024-12-25t10:30:00z"; "2024-12-25T10:30:00.123456+09:00";
        "2024-12-25T23:59:59-23:59"; "1998-12-31T23:59:60Z"; "1999-01-01T08:59:60+09:00" ]
    ~no:
      [ "2024-12-25T10:30:00"; "2024-13-45T99:99:99Z"; "2024-02-30T10:30:00Z"; "2024-12-25T24:00:00Z";
        "2024-12-25T10:60:00Z"; "2024-12-25T10:30:61Z"; "2024-12-25T10:30:60Z"; "2024-12-25T10:30:00.Z";
        "2024-12-25T10:30:00+0900"; "2024-12-25T10:30:00+24:00"; "2024-12-25T10:30:00+09:60";
        "2024-12-25 10:30:00Z"; "2024-12-25T10:30:00Zjunk" ];
  check (decoded Alcotest.string) "a UUID in lower case" (Ok "550e8400-e29b-41d4-a716-446655440000")
    (Schema.decode (Schema.string ~format:`Uuid ()) (`String "550E8400-E29B-41D4-A716-446655440000"))

(** {1 Numbers} *)

let too_small ?(exclusive = false) minimum = Error.Too_small { minimum; exclusive }
let too_large ?(exclusive = false) maximum = Error.Too_large { maximum; exclusive }

let test_int () =
  let whole = Schema.int () in
  List.iter
    (fun (text, expected) -> check (decoded Alcotest.int) text (Ok expected) (decode whole text))
    [ ("42", 42); ("3.0", 3); ("1e3", 1000); ("-0.0", 0); ("4611686018427387903", max_int) ];
  List.iter
    (fun (schema, text, expected) -> check (Alcotest.list code) text expected (codes (decode schema text)))
    [ (whole, "3.5", [ Error.Wrong_type Integer ]);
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
    (fun value -> refused any (`Float value) [ Error.Wrong_type Number ])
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

(* Looking for each item in all of the others would take a minute. *)
let test_many_distinct_items () =
  let count = 100_000 in
  let items : Yojson.Safe.t = `List (List.init count (fun i -> `Int i)) in
  let before = Sys.time () in
  let read = Schema.(decode (list ~unique_items:true (int ()))) items in
  let seconds = Sys.time () -. before in
  check Alcotest.int "all of them" count (match read with Ok items -> List.length items | Error _ -> 0);
  if seconds > 10. then failf "%.1f seconds of CPU time" seconds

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
  check (Alcotest.list code) "a value that JSON cannot print" [ Error.Duplicate_item ]
    (codes (Schema.decode schema (`List [ `Float Float.nan; `Float Float.nan ])))

let test_missing_and_null () =
  let missing_or_null = Schema.(obj (optional_field "nick" (nullable (string ())))) in
  let nick = decoded (option (option Alcotest.string)) in
  check nick "missing" (Ok None) (decode missing_or_null "{}");
  check nick "null" (Ok (Some None)) (decode missing_or_null {|{"nick":null}|});
  check nick "there" (Ok (Some (Some "x"))) (decode missing_or_null {|{"nick":"x"}|});
  let optional = Schema.(obj (optional_field "nick" (string ()))) in
  check (Alcotest.list code) "null is not missing" [ Error.Wrong_type String ] (codes (decode optional {|{"nick":null}|}));
  (* In a form, an input that somebody has emptied. *)
  let due = Schema.(optional_field "due" (nullable (string ~format:`Date ()))) in
  check nick "not in the form" (Ok None) (Schema.decode_pairs due []);
  check nick "emptied" (Ok (Some None)) (Schema.decode_pairs due [ ("due", "") ]);
  check nick "a date" (Ok (Some (Some "2024-02-29"))) (Schema.decode_pairs due [ ("due", "2024-02-29") ]);
  let checked = Schema.(optional_field "due" (map Result.ok (any_of [ nullable (string ~format:`Date ()) ]))) in
  check nick "emptied, inside other schemas" (Ok (Some None)) (Schema.decode_pairs checked [ ("due", "") ]);
  let limit = Schema.(field ~default:(Some 20) "limit" (nullable (int ()))) in
  let number = decoded (option Alcotest.int) in
  check number "the default" (Ok (Some 20)) (Schema.decode_pairs limit []);
  check number "no limit" (Ok None) (Schema.decode_pairs limit [ ("limit", "") ])

type status = Draft | Published

let test_enum_and_const () =
  let status = Schema.enum [ ("draft", Draft); ("published", Published) ] in
  check Alcotest.bool "the value of the name" true (decode status {|"published"|} = Ok Published);
  check (Alcotest.list code) "another name" [ Error.Not_in_enum [ "draft"; "published" ] ] (codes (decode status {|"x"|}));
  List.iter
    (fun (constant, text, expected) ->
      check (Alcotest.list code) text expected (codes (decode (Schema.const constant) text)))
    [ (`String "v1", {|"v1"|}, []);
      (`String "v1", {|"v2"|}, [ Error.Not_constant (`String "v1") ]);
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
    [ ({|{"type":"circle"}|}, { Error.path = [ "radius" ]; code = Required });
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

(* What a union without recursion has read before is not kept. *)
let test_memory_of_a_union () =
  let items : Yojson.Safe.t = `List (List.init 10_000 (fun i -> `Int i)) in
  let bytes schema =
    let before = Gc.allocated_bytes () in
    let read = Schema.decode schema items in
    let after = Gc.allocated_bytes () in
    check Alcotest.bool "accepted" true (Result.is_ok read);
    after -. before
  in
  let numbers = Schema.(list (int ())) in
  let alone = bytes numbers and in_a_union = bytes (Schema.any_of [ numbers ]) in
  if in_a_union > 1.1 *. alone then failf "%.0f bytes for a list, %.0f in a union" alone in_a_union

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

(* Two schemas that contain each other. *)
type term = Number of int | Call of { name : string; arguments : argument list }
and argument = Plain of term | Labelled of string * term

let term =
  Schema.(
    recursive "Term" (fun term ->
        let argument =
          recursive "Argument" (fun _ ->
              any_of
                [ obj
                    (let+ label = field "label" (string ())
                     and+ value = field "value" term in
                     Labelled (label, value));
                  map (fun term -> Ok (Plain term)) term ])
        in
        any_of
          [ map (fun n -> Ok (Number n)) (int ());
            obj
              (let+ name = field "name" (string ())
               and+ arguments = field "arguments" (list argument) in
               Call { name; arguments }) ]))

let test_mutually_recursive () =
  check Alcotest.bool "nested" true
    (decode term {|{"name":"add","arguments":[1,{"label":"by","value":{"name":"negate","arguments":[2]}}]}|}
     = Ok
         (Call
            { name = "add";
              arguments =
                [ Plain (Number 1); Labelled ("by", Call { name = "negate"; arguments = [ Plain (Number 2) ] }) ] }));
  match Schema.json_schema term with
  | `Assoc keywords ->
    let definitions = match List.assoc_opt "$defs" keywords with Some (`Assoc named) -> List.map fst named | _ -> [] in
    check (Alcotest.list Alcotest.string) "both are written once" [ "Argument"; "Term" ] definitions
  | _ -> fail "not an object"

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
  List.iter
    (fun (word, expected) -> value Alcotest.bool Schema.bool word expected)
    [ ("true", true); ("1", true); ("yes", true); ("on", true); ("True", true); ("ON", true);
      ("false", false); ("0", false); ("no", false); ("off", false); ("False", false); ("OFF", false) ];
  value Alcotest.int Schema.(map (fun n -> Ok (n + 1)) (int ())) "5" 6;
  value (option Alcotest.int) Schema.(nullable (int ())) "" None;
  value (option Alcotest.int) Schema.(nullable (int ())) "5" (Some 5);
  value Alcotest.int Schema.(enum [ ("one", 1) ]) "one" 1;
  value Alcotest.unit (Schema.const (`Int 1)) "1" ();
  value Alcotest.unit (Schema.const (`String "v1")) "v1" ();
  value Alcotest.unit (Schema.const (`Bool true)) "yes" ();
  value Alcotest.string (Schema.any_of [ Schema.(map (fun _ -> Ok "number") (int ())); Schema.string () ]) "5" "number";
  value (Alcotest.list Alcotest.int) Schema.(list (int ())) "5" [ 5 ];
  value (Alcotest.float 0.) (Schema.(map (function Circle r -> Ok r | Square _ | Nothing -> Error "") shape))
    {|{"type":"circle","radius":2}|} 2.;
  let wrong label schema texts expected = check (Alcotest.list code) label expected (read schema texts) in
  List.iter
    (fun text -> wrong text (Schema.int ()) [ text ] [ Error.Wrong_type Integer ])
    [ "0x10"; "1_000"; "+5"; " 5"; "5 "; "5.0"; "1e3"; ""; "-"; "五" ];
  List.iter
    (fun text -> wrong text (Schema.float ()) [ text ] [ Error.Wrong_type Number ])
    [ "0x1p3"; "1_0.5"; "nan"; "inf"; "5."; "1e999"; "" ];
  wrong "yes?" Schema.bool [ "yes?" ] [ Error.Wrong_type Boolean ];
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

(* Somebody who may choose each thing once could write its number in another way. *)
let test_distinct_texts () =
  let read schema texts =
    let fields = Schema.(field "x" (list ~unique_items:true schema)) in
    match Schema.decode_pairs fields (List.map (fun text -> ("x", text)) texts) with
    | Ok _ -> []
    | Error errors -> errors
  in
  let compare_with expected schema texts =
    check (Alcotest.list error) (String.concat " and " texts) expected (read schema texts)
  in
  let same schema = compare_with [ { path = [ "x"; "1" ]; code = Duplicate_item } ] schema
  and different schema = compare_with [] schema in
  let number = Schema.(map (fun n -> Ok (string_of_int n)) (int ())) in
  same (Schema.int ()) [ "2"; "02" ];
  same (Schema.float ()) [ "2"; "2.0" ];
  same (Schema.float ()) [ "1000"; "1e3" ];
  same Schema.bool [ "true"; "on" ];
  same (Schema.const (`Int 2)) [ "2"; "02" ];
  same number [ "2"; "02" ];
  same (Schema.nullable number) [ "2"; "02" ];
  same (Schema.named "Number" number) [ "2"; "02" ];
  same Schema.json [ "[1]"; "[1.0]" ];
  same Schema.(obj (return ())) [ {|{"a":1,"b":2}|}; {|{"b":2,"a":1}|} ];
  different (Schema.int ()) [ "2"; "3" ];
  different (Schema.string ()) [ "2"; "02" ];
  different (Schema.nullable number) [ ""; "0" ];
  (* The first one of a union that reads a text says what it is. *)
  same Schema.(any_of [ number; string () ]) [ "2"; "02" ];
  different Schema.(any_of [ string (); number ]) [ "2"; "02" ];
  let not_a_number index : Error.t = { path = [ "x"; index ]; code = Wrong_type Integer } in
  compare_with [ not_a_number "0"; not_a_number "1" ] (Schema.int ()) [ "two"; "three" ]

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
    | Error errors -> failf "%s: %s" label (Yojson.Safe.to_string (Error.to_json errors))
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
  check (Alcotest.list code) "JSON has no files" [ Error.Not_a_file ] (codes (Schema.decode Schema.file (`String "a.png")))

(* A script can give a part of a form the type [text/plain] only with a [Blob], and then the
   part has the name of a file. *)
let test_texts_as_files () =
  let blob ?(content_type = "text/plain") content : string * Kirin.Multipart.file =
    ("x", { filename = "blob"; content_type = Some content_type; content })
  in
  let accepted testable what schema files expected =
    check (decoded testable) what (Ok expected) (Schema.decode_pairs ~files (Schema.field "x" schema) [])
  in
  accepted Alcotest.string "a text" (Schema.string ()) [ blob "민아" ] "민아";
  accepted Alcotest.string "with parameters" (Schema.string ()) [ blob ~content_type:"Text/Plain;charset=UTF-8" "a" ] "a";
  accepted Alcotest.int "a number" (Schema.int ()) [ blob "7" ] 7;
  accepted Alcotest.string "a union" Schema.(any_of [ enum [ ("a", "A") ]; string () ]) [ blob "a" ] "A";
  accepted (Alcotest.list Alcotest.int) "a list" Schema.(list (int ())) [ blob "1"; blob "2" ] [ 1; 2 ];
  accepted (Alcotest.list Alcotest.int) "JSON" Schema.(obj (field "x" (list (int ())))) [ blob {|{"x":[1]}|} ] [ 1 ];
  let color = Schema.(named "Color" (enum [ ("red", "Red") ])) in
  accepted Alcotest.string "one with a name" color [ blob "red" ] "Red";
  let read schema files = codes (Schema.decode_pairs ~files (Schema.field "x" schema) []) in
  let refused what schema files expected = check (Alcotest.list code) what expected (read schema files) in
  refused "another type" (Schema.string ()) [ blob ~content_type:"text/html" "a" ] [ Error.Wrong_type String ];
  refused "bytes that are no text" (Schema.string ()) [ blob "\xff" ] [ Not_utf_8 ];
  refused "what is wrong as a text" (Schema.int ()) [ blob "a" ] [ Wrong_type Integer ];
  check (decoded (option Alcotest.int)) "an empty one, for a field that may be missing" (Ok None)
    (Schema.decode_pairs ~files:[ blob "" ] Schema.(optional_field "x" (int ())) []);
  (* Where a file has a place, it is one. *)
  let text_or_file = Schema.(any_of [ string (); map (fun _ -> Ok "a file") file ]) in
  accepted Alcotest.string "a file of this type" text_or_file [ blob "a" ] "a file";
  accepted (Alcotest.list Alcotest.string) "a list of them" (Schema.list text_or_file) [ blob "a" ] [ "a file" ]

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
        ("a limit that is not a number", fun () -> ignore (float ~minimum:Float.nan ()));
        ("a limit without end", fun () -> ignore (float ~exclusive_maximum:Float.infinity ()));
        ("an int above the maximum", fun () -> ignore (int ~minimum:2 ~maximum:1 ()));
        ("a float above the maximum", fun () -> ignore (float ~minimum:0.2 ~maximum:0.1 ()));
        ("nothing between the limits", fun () -> ignore (float ~exclusive_minimum:2. ~exclusive_maximum:1. ()));
        ("a text longer than allowed", fun () -> ignore (string ~min_length:2 ~max_length:1 ()));
        ("a negative length", fun () -> ignore (string ~min_length:(-1) ()));
        ("a negative maximum length", fun () -> ignore (string ~max_length:(-1) ()));
        ("more items than allowed", fun () -> ignore (list ~min_items:2 ~max_items:1 bool));
        ("no names", fun () -> ignore (enum []));
        ("a name twice", fun () -> ignore (enum [ ("a", 1); ("a", 2) ]));
        ("no branches", fun () -> ignore (any_of []));
        ("a field twice", fun () -> ignore (( and+ ) (field "a" bool) (field "a" bool)));
        ("the tag is a field", fun () -> ignore (tagged "type" [ ("a", field "type" bool) ]));
        ("itself without a field", fun () -> ignore (recursive "R" (fun r -> any_of [ bool; r ])));
        ( "itself through another one",
          fun () -> ignore (recursive "A" (fun a -> map Result.ok (recursive "B" (fun _ -> any_of [ bool; a ])))) );
        ("a name for a reference", fun () -> ignore (recursive "a/b" (fun _ -> bool)));
        ("a name with a space", fun () -> ignore (named "a b" bool));
        ("no name", fun () -> ignore (named "" bool));
        ("two schemas with one name", fun () -> ignore (json_schema (any_of [ named "Same" bool; named "Same" bool ])));
        ( "two recursive schemas with one name",
          fun () ->
            let one () = recursive "Same" (fun same -> map (fun _ -> Ok ()) (list same)) in
            ignore (json_schema (any_of [ one (); one () ])) ) ]

(** {1 Documents} *)

let json = testable (Yojson.Safe.pretty_print ~std:false) ( = )

let test_json_schema () =
  let product =
    Schema.(
      let+ name = field "name" (string ~min_length:1 ~max_length:100 ~pattern:"^[^<]*$" ~format:`Uuid ())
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
           "ids":{"anyOf":[{"type":"boolean"},{"type":"array","items":{"type":"integer","const":1},"minItems":1,"uniqueItems":true}]}},
         "required":["name","price","ids"],"additionalProperties":false}|})
    (Schema.json_schema (Schema.obj ~additional:false product));
  let place =
    Schema.(
      let+ city = field ~description:"The name of a city" "city" (string ())
      and+ days = field ~default:1 ~description:"How far ahead" "days" (int ())
      and+ near = optional_field ~description:"Somewhere else" "near" tree in
      (city, days, near))
  in
  check json "what the fields are for"
    (parse
       {|{"type":"object","properties":{
           "city":{"type":"string","description":"The name of a city"},
           "days":{"type":"integer","description":"How far ahead"},
           "near":{"$ref":"#/$defs/Tree","description":"Somewhere else"}},
         "required":["city"],
         "$defs":{"Tree":{"type":"object",
           "properties":{"value":{"type":"integer"},"children":{"type":"array","items":{"$ref":"#/$defs/Tree"}}},
           "required":["value"]}}}|})
    (Schema.json_schema (Schema.obj place));
  check json "a union with a tag"
    (parse
       {|{"oneOf":[
           {"type":"object","properties":{"type":{"type":"string","const":"circle"},"radius":{"type":"number"}},"required":["type","radius"]},
           {"type":"object","properties":{"type":{"type":"string","const":"square"},"side":{"type":"number"}},"required":["type","side"]},
           {"type":"object","properties":{"type":{"type":"string","const":"nothing"}},"required":["type"]}]}|})
    (Schema.json_schema shape);
  check json "a constant" (parse {|{"type":"boolean","const":true}|}) (Schema.json_schema (Schema.const (`Bool true)));
  check json "a recursive schema"
    (parse
       {|{"type":"array","items":{"$ref":"#/$defs/Tree"},
          "$defs":{"Tree":{"type":"object",
            "properties":{"value":{"type":"integer"},"children":{"type":"array","items":{"$ref":"#/$defs/Tree"}}},
            "required":["value"]}}}|})
    (Schema.json_schema (Schema.list tree));
  let color = Schema.(named "Color" (enum [ ("red", ()); ("blue", ()) ])) in
  check json "a schema with a name is there once"
    (parse
       {|{"type":"object","properties":{"front":{"$ref":"#/$defs/Color"},"back":{"$ref":"#/$defs/Color"}},
          "required":["front","back"],
          "$defs":{"Color":{"type":"string","enum":["red","blue"]}}}|})
    (Schema.json_schema Schema.(obj (( and+ ) (field "front" color) (field "back" color))));
  check json "a file" (parse {|{"contentMediaType":"application/octet-stream"}|}) (Schema.json_schema Schema.file);
  List.iter
    (fun (format, name) ->
      check json name (`Assoc [ ("type", `String "string"); ("format", `String name) ])
        (Schema.json_schema (Schema.string ~format ())))
    [ (`Email, "email"); (`Uuid, "uuid"); (`Http_url, "uri"); (`Date, "date"); (`Date_time, "date-time") ]

(* A name is for documents, and nobody else notices it. *)
let test_named () =
  let some_numbers = Schema.(list ~max_items:2 (int ())) in
  let named = Schema.named "Numbers" some_numbers in
  let same what expected read =
    check (decoded (Alcotest.list int)) what expected (read named);
    check (decoded (Alcotest.list int)) (what ^ ", without the name") expected (read some_numbers)
  in
  same "a value" (Ok [ 1; 2 ]) (fun schema -> decode schema "[1,2]");
  same "an error"
    (Error [ { path = [ "1" ]; code = Wrong_type Integer } ])
    (fun schema -> decode schema {|[1,"2"]|});
  same "in a form" (Ok [ 1; 2 ]) (fun schema ->
    Schema.decode_pairs (Schema.field "n" schema) [ ("n", "1"); ("n", "2") ]);
  same "with nothing in it" (Ok []) (fun schema ->
    Schema.decode_pairs (Schema.field ~default:[] "n" schema) [ ("n", "") ])

(* Programs compare with these names. *)
let test_error_names () =
  let name code =
    match Error.to_json [ { path = []; code } ] with
    | `List [ `Assoc [ ("path", `String "root"); ("message", `String _); ("code", `String name) ] ] -> name
    | _ -> fail "not the shape of an error"
  in
  List.iter
    (fun (code, expected) -> check Alcotest.string expected expected (name code))
    [ (Error.Required, "required_field");
      (Repeated_field, "repeated_field");
      (Unknown_field, "unknown_field");
      (Wrong_type String, "type_error");
      (Not_a_file, "not_a_file");
      (Not_utf_8, "invalid_utf8");
      (Too_short { min_length = 1 }, "string_too_short");
      (Too_long { max_length = 1 }, "string_too_long");
      (Wrong_pattern { pattern = "a" }, "pattern_mismatch");
      (Wrong_format `Email, "format_invalid");
      (too_small (`Int 1), "number_too_small");
      (too_large (`Int 1), "number_too_large");
      (Not_multiple_of (`Int 2), "not_multiple_of");
      (Too_few_items { min_items = 1 }, "array_too_short");
      (Too_many_items { max_items = 1 }, "array_too_long");
      (Duplicate_item, "duplicate_item");
      (Not_in_enum [ "a" ], "invalid_enum");
      (Not_constant (`Int 1), "const_mismatch");
      (No_match, "any_of_none");
      (Refused "no", "custom_validation");
      (Not_json { offset = 0; reason = Unexpected_end }, "parse_error");
      (More_errors { omitted = 1 }, "more_errors") ]

let test_numbers_in_messages () =
  List.iter
    (fun (number, expected) ->
      check Alcotest.string expected ("must be at least " ^ expected)
        (Error.message { path = []; code = too_small number }))
    [ (`Int 3, "3"); (`Float 0.07, "0.07"); (`Float 100., "100"); (`Float (0.1 +. 0.2), "0.30000000000000004") ]

let test_errors_to_json () =
  check json "the shape"
    (parse
       {|[{"path":"items.0.price","message":"must be greater than 0","code":"number_too_small"},
          {"path":"root","message":"must be an object","code":"type_error"}]|})
    (Error.to_json
       [ { path = [ "items"; "0"; "price" ]; code = too_small ~exclusive:true (`Float 0.) };
         { path = []; code = Wrong_type Object } ])

(** {1 Requests} *)

let urlencoded = "application/x-www-form-urlencoded"

let request ?(target = "/") ?content_type body =
  let headers = match content_type with Some value -> [ ("Content-Type", value) ] | None -> [] in
  Kirin.Request.make `POST target ~headers ~body

let json_request = request ~target:"/" ~content_type:"application/json"

(* The status, and the text or what a problem has for programs. *)
let answer response =
  let body =
    match Kirin.Response.body response with
    | Kirin.Response.String body -> body
    | Kirin.Response.Problem { members; _ } -> Yojson.Safe.to_string (`Assoc members)
    | Kirin.Response.(Stream _ | Upgrade _) -> fail "not a text"
  in
  (Http.Status.to_int (Kirin.Response.status response), body)

let test_requests () =
  let hello user _req = Kirin.text ("hello " ^ user.name) in
  let from_json = Kirin.validated (Schema.obj user) hello in
  let from_query = Kirin.validated_query user hello in
  let from_form = Kirin.validated_form user hello in
  let same = check (pair Alcotest.int Alcotest.string) in
  same "JSON" (200, "hello Ann") (answer (from_json (json_request {|{"name":"Ann"}|})));
  same "query" (200, "hello Ann") (answer (from_query (request ~target:"/?name=Ann&age=3" "")));
  same "form" (200, "hello Ann") (answer (from_form (request ~content_type:urlencoded "name=Ann&age=")));
  same "form with a charset" (200, "hello Ann")
    (answer (from_form (request ~content_type:"Application/X-WWW-Form-Urlencoded; charset=UTF-8" "name=Ann")));
  same "a missing parameter"
    (400, {|{"errors":[{"path":"name","message":"is required","code":"required_field"}]}|})
    (answer (from_query (request ~target:"/?age=3" "")));
  same "not JSON"
    (400, {|{"errors":[{"path":"root","message":"must be JSON: byte 8: unexpected 'N'","code":"parse_error"}]}|})
    (answer (from_json (json_request {|{"name":NaN}|})));
  same "too many fields"
    (413, {|{"errors":[{"path":"root","message":"more than 1000 fields","code":"too_many_fields"}]}|})
    (answer (from_form (request ~content_type:urlencoded (String.concat "&" (List.init 1001 (fun _ -> "a"))))));
  same "too many parameters"
    (413, {|{"errors":[{"path":"root","message":"more than 1000 fields","code":"too_many_fields"}]}|})
    (answer (from_query (request ~target:("/?name=Ann" ^ String.concat "" (List.init 1000 (fun _ -> "&a"))) "")));
  List.iter
    (fun content_type ->
      same "not a form"
        ( 415,
          {|{"errors":[{"path":"root","message":"the Content-Type is neither application/x-www-form-urlencoded nor multipart/form-data","code":"not_a_form"}]}|} )
        (answer (from_form (request ?content_type "name=Ann"))))
    [ None; Some "application/json"; Some "application/x-www-form-urlencoded2"; Some "" ];
  (* A page of another site can send the first five with the cookies of a user. *)
  List.iter
    (fun content_type ->
      same "another type than JSON"
        ( 415,
          {|{"errors":[{"path":"root","message":"the Content-Type is neither application/json nor a type that ends in +json","code":"not_json"}]}|} )
        (answer (from_json (request ?content_type {|{"name":"Ann"}|}))))
    [ None; Some "text/plain"; Some urlencoded; Some "multipart/form-data; boundary=B";
      Some "text/plain; application/json"; Some "application/jsonl"; Some "" ];
  List.iter
    (fun content_type ->
      same content_type (200, "hello Ann")
        (answer (from_json (request ~content_type {|{"name":"Ann"}|}))))
    [ "application/json;charset=utf-8"; "Application/JSON"; "application/vnd.api+json; version=1";
      "application/merge-patch+json" ]

(* Something for the many clients that show only this. *)
let test_first_error_in_words () =
  let same expected json =
    match Kirin.Response.body (Kirin.validated (Schema.obj user) (fun _ _ -> Kirin.text "") (json_request json)) with
    | Kirin.Response.Problem { detail; _ } -> check (option Alcotest.string) json (Some expected) detail
    | Kirin.Response.(String _ | Stream _ | Upgrade _) -> fail "not a problem"
  in
  same "name is required" "{}";
  same "name must be a string (and more)" {|{"name":1,"age":"a"}|};
  same "the input must be an object" "1"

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
    match Kirin.Response.body (Input.response (Bad_upload error)) with
    | Kirin.Response.Problem
        { members = [ ("errors", `List [ `Assoc [ ("path", `String path); ("message", _); ("code", `String name) ] ]) ]; _ } ->
      (name, path)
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
        Test_client.with_client ~limits (fun ~sleep:_ request ->
          Kirin.Response.to_http (handler (Kirin.Request.of_connection request)))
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
    {|{"title":"Content Too Large","status":413,"detail":"the body is longer than 20 bytes","errors":[{"path":"root","message":"the body is longer than 20 bytes","code":"too_large"}]}|};
  answers "the client stops sending" ~length:20 ~body:"x" ~status:408
    {|{"title":"Request Timeout","status":408,"detail":"the client stopped sending the body","errors":[{"path":"root","message":"the client stopped sending the body","code":"timed_out"}]}|}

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
          quick "many distinct items" test_many_distinct_items;
          quick "missing and null" test_missing_and_null;
          quick "enum and const" test_enum_and_const;
          quick "unknown and repeated names" test_names;
          quick "tagged" test_tagged;
          quick "any_of" test_any_of;
          quick "memory of a union" test_memory_of_a_union;
          quick "map" test_map;
          quick "recursive" test_recursive;
          quick "mutually recursive" test_mutually_recursive;
          quick "named" test_named;
          quick "nested unions read each value once" test_nested_unions ] );
      ( "forms",
        [ quick "conversions" test_conversions;
          quick "the same item in two texts" test_distinct_texts;
          quick "the position in a repeated name" test_error_index;
          quick "files" test_files;
          quick "texts that come as files" test_texts_as_files ] );
      ("declarations", [ quick "wrong ones raise" test_wrong_declarations ]);
      ( "documents",
        [ quick "JSON Schema" test_json_schema;
          quick "names of errors" test_error_names;
          quick "numbers in messages" test_numbers_in_messages;
          quick "errors as JSON" test_errors_to_json ] );
      ( "requests",
        [ quick "validated, validated_query, validated_form" test_requests;
          quick "the first error in words" test_first_error_in_words;
          quick "uploads" test_uploads;
          quick "a body that cannot be read" test_unreadable_body ] ) ]
