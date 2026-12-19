(** Relay Support Tests *)

open Alcotest

(* Global ID Tests *)

let test_global_id_encode () =
  let encoded = Kirin.Graphql_relay.to_global_id "User" "123" in
  (* "User:123" base64 encoded is "VXNlcjoxMjM=" *)
  check string "encode" "VXNlcjoxMjM=" encoded

let test_global_id_decode () =
  let encoded = "VXNlcjoxMjM=" in
  match Kirin.Graphql_relay.from_global_id encoded with
  | Some (type_name, id) ->
    check string "type name" "User" type_name;
    check string "id" "123" id
  | None -> fail "decode failed"

let test_global_id_decode_invalid () =
  let encoded = "InvalidBase64" in
  match Kirin.Graphql_relay.from_global_id encoded with
  | Some _ -> fail "should fail"
  | None -> () (* decode failed as expected *)

(* Connection Tests *)

type user = { id : string; name : string }

(* Unwraps the connection for arguments that must be accepted; an [Error]
   fails the test with its message. *)
let connection_ok ?max_page_size list args =
  match Kirin.Graphql_relay.connection_from_list ?max_page_size list args with
  | Ok conn -> conn
  | Error e ->
    failf "unexpected Error: %s" (Kirin.Graphql_relay.connection_error_message e)

let test_connection_from_list_simple () =
  let users = [
    { id = "1"; name = "Alice" };
    { id = "2"; name = "Bob" };
    { id = "3"; name = "Charlie" };
  ] in
  
  let args = Kirin.Graphql_relay.get_args None None None None in
  let conn = connection_ok users args in
  
  check int "total count" 3 (List.length conn.edges);
  check (option int) "total count field" (Some 3) conn.total_count;
  check bool "has next" false conn.page_info.has_next_page;
  check bool "has prev" false conn.page_info.has_previous_page

let test_connection_from_list_slice () =
  let users = [
    { id = "1"; name = "Alice" };
    { id = "2"; name = "Bob" };
    { id = "3"; name = "Charlie" };
    { id = "4"; name = "David" };
    { id = "5"; name = "Eve" };
  ] in
  
  (* first: 2 *)
  let args = Kirin.Graphql_relay.get_args (Some 2) None None None in
  let conn = connection_ok users args in
  
  check int "edges count" 2 (List.length conn.edges);
  check string "first edge" "Alice" (List.hd conn.edges).node.name;
  check string "first id" "1" (List.hd conn.edges).node.id;
  check bool "has next" true conn.page_info.has_next_page;
  check bool "has prev" false conn.page_info.has_previous_page

let test_connection_from_list_pagination () =
  let users = [
    { id = "1"; name = "Alice" };
    { id = "2"; name = "Bob" };
    { id = "3"; name = "Charlie" };
    { id = "4"; name = "David" };
    { id = "5"; name = "Eve" };
  ] in
  
  (* first: 2, after: "1" (index 1 -> Bob) *)
  (* Start index should be 1 + 1 = 2 (Charlie) *)
  (* Note: "1" encoded in base64 is "MQ==" *)
  let args = Kirin.Graphql_relay.get_args (Some 2) (Some "MQ==") None None in
  let conn = connection_ok users args in
  
  check int "edges count" 2 (List.length conn.edges);
  check string "first edge" "Charlie" (List.hd conn.edges).node.name;
  check string "last edge" "David" (List.rev conn.edges |> List.hd).node.name;
  
  check bool "has next" true conn.page_info.has_next_page;
  check bool "has prev" true conn.page_info.has_previous_page

(* Backward Pagination Tests *)

let users_5 = [
  { id = "1"; name = "Alice" };
  { id = "2"; name = "Bob" };
  { id = "3"; name = "Charlie" };
  { id = "4"; name = "David" };
  { id = "5"; name = "Eve" };
]

(* Cursor for index 3 (David) = base64("3") = "Mw==" *)
let cursor_3 = "Mw=="
(* Cursor for index 1 (Bob) = base64("1") = "MQ==" *)
let cursor_1 = "MQ=="
(* Cursor for index 4 (Eve) = base64("4") = "NA==" *)
let cursor_4 = "NA=="

let test_last_only () =
  (* last: 2 -> take the last 2 of [Alice, Bob, Charlie, David, Eve] = [David, Eve] *)
  let args = Kirin.Graphql_relay.get_args None None (Some 2) None in
  let conn = connection_ok users_5 args in

  check int "edges count" 2 (List.length conn.edges);
  check string "first edge" "David" (List.hd conn.edges).node.name;
  check string "last edge" "Eve" (List.rev conn.edges |> List.hd).node.name;
  check bool "has next" false conn.page_info.has_next_page;
  check bool "has prev" true conn.page_info.has_previous_page

let test_last_with_before () =
  (* last: 2, before: cursor_3 (index 3 = David)
     before removes David and Eve -> [Alice, Bob, Charlie]
     last: 2 -> [Bob, Charlie] *)
  let args = Kirin.Graphql_relay.get_args None None (Some 2) (Some cursor_3) in
  let conn = connection_ok users_5 args in

  check int "edges count" 2 (List.length conn.edges);
  check string "first edge" "Bob" (List.hd conn.edges).node.name;
  check string "last edge" "Charlie" (List.rev conn.edges |> List.hd).node.name;
  check bool "has next" true conn.page_info.has_next_page;
  check bool "has prev" true conn.page_info.has_previous_page

let test_before_only () =
  (* before: cursor_3 (index 3 = David)
     returns [Alice, Bob, Charlie] (indices 0,1,2)
     has_next = true because David, Eve exist after slice *)
  let args = Kirin.Graphql_relay.get_args None None None (Some cursor_3) in
  let conn = connection_ok users_5 args in

  check int "edges count" 3 (List.length conn.edges);
  check string "first edge" "Alice" (List.hd conn.edges).node.name;
  check string "last edge" "Charlie" (List.rev conn.edges |> List.hd).node.name;
  check bool "has next" true conn.page_info.has_next_page;
  check bool "has prev" false conn.page_info.has_previous_page

let test_after_and_before () =
  (* after: cursor_1 (index 1 = Bob), before: cursor_4 (index 4 = Eve)
     after removes Alice and Bob -> start at index 2
     before removes Eve -> end at index 4
     result: [Charlie, David] (indices 2,3)
     has_next = true (Eve excluded by before)
     has_prev = true (Alice, Bob excluded by after) *)
  let args = Kirin.Graphql_relay.get_args None (Some cursor_1) None (Some cursor_4) in
  let conn = connection_ok users_5 args in

  check int "edges count" 2 (List.length conn.edges);
  check string "first edge" "Charlie" (List.hd conn.edges).node.name;
  check string "last edge" "David" (List.rev conn.edges |> List.hd).node.name;
  check bool "has next" true conn.page_info.has_next_page;
  check bool "has prev" true conn.page_info.has_previous_page

let test_first_and_last () =
  (* first: 3, last: 2 on [Alice, Bob, Charlie, David, Eve]
     first: 3 -> [Alice, Bob, Charlie]
     last: 2 -> [Bob, Charlie] *)
  let args = Kirin.Graphql_relay.get_args (Some 3) None (Some 2) None in
  let conn = connection_ok users_5 args in

  check int "edges count" 2 (List.length conn.edges);
  check string "first edge" "Bob" (List.hd conn.edges).node.name;
  check string "last edge" "Charlie" (List.rev conn.edges |> List.hd).node.name;
  check bool "has next" true conn.page_info.has_next_page;
  check bool "has prev" true conn.page_info.has_previous_page

let test_last_larger_than_list () =
  (* last: 10 on 5 items -> returns all 5 *)
  let args = Kirin.Graphql_relay.get_args None None (Some 10) None in
  let conn = connection_ok users_5 args in

  check int "edges count" 5 (List.length conn.edges);
  check string "first edge" "Alice" (List.hd conn.edges).node.name;
  check string "last edge" "Eve" (List.rev conn.edges |> List.hd).node.name;
  check bool "has next" false conn.page_info.has_next_page;
  check bool "has prev" false conn.page_info.has_previous_page

let test_backward_page_walk () =
  (* Simulate backward pagination: page 1 = last 2, then last 2 before start_cursor *)
  let args1 = Kirin.Graphql_relay.get_args None None (Some 2) None in
  let conn1 = connection_ok users_5 args1 in

  check int "page 1 count" 2 (List.length conn1.edges);
  check string "page 1 first" "David" (List.hd conn1.edges).node.name;
  check string "page 1 last" "Eve" (List.rev conn1.edges |> List.hd).node.name;
  check bool "page 1 has prev" true conn1.page_info.has_previous_page;

  (* Use start_cursor of page 1 as before for page 2 *)
  let before_cursor = Option.get conn1.page_info.start_cursor in
  let args2 = Kirin.Graphql_relay.get_args None None (Some 2) (Some before_cursor) in
  let conn2 = connection_ok users_5 args2 in

  check int "page 2 count" 2 (List.length conn2.edges);
  check string "page 2 first" "Bob" (List.hd conn2.edges).node.name;
  check string "page 2 last" "Charlie" (List.rev conn2.edges |> List.hd).node.name;
  check bool "page 2 has prev" true conn2.page_info.has_previous_page;

  (* Page 3: last page *)
  let before_cursor2 = Option.get conn2.page_info.start_cursor in
  let args3 = Kirin.Graphql_relay.get_args None None (Some 2) (Some before_cursor2) in
  let conn3 = connection_ok users_5 args3 in

  check int "page 3 count" 1 (List.length conn3.edges);
  check string "page 3 first" "Alice" (List.hd conn3.edges).node.name;
  check bool "page 3 has prev" false conn3.page_info.has_previous_page

let test_empty_list_backward () =
  let args = Kirin.Graphql_relay.get_args None None (Some 2) None in
  let conn = connection_ok [] args in

  check int "edges count" 0 (List.length conn.edges);
  check bool "has next" false conn.page_info.has_next_page;
  check bool "has prev" false conn.page_info.has_previous_page;
  check (option string) "start_cursor" None conn.page_info.start_cursor;
  check (option string) "end_cursor" None conn.page_info.end_cursor

let global_id_tests = [
  "encode", `Quick, test_global_id_encode;
  "decode", `Quick, test_global_id_decode;
  "decode invalid", `Quick, test_global_id_decode_invalid;
]

let connection_tests = [
  "simple list", `Quick, test_connection_from_list_simple;
  "slice list", `Quick, test_connection_from_list_slice;
  "forward pagination", `Quick, test_connection_from_list_pagination;
]

let backward_tests = [
  "last only", `Quick, test_last_only;
  "last with before", `Quick, test_last_with_before;
  "before only", `Quick, test_before_only;
  "after and before", `Quick, test_after_and_before;
  "first and last combined", `Quick, test_first_and_last;
  "last larger than list", `Quick, test_last_larger_than_list;
  "backward page walk", `Quick, test_backward_page_walk;
  "empty list backward", `Quick, test_empty_list_backward;
]

(* Cursor and page-size tests.

   1. A cursor this module did not issue, a cursor outside the list, and a
      negative [first]/[last] return [Error] with a specific constructor.
      The old code read any unparsable cursor as index 0, which turned a
      bad [after] into "the first page".
   2. [first] / [last] above the cap are clamped before the slice math,
      so [first: huge] cannot drive an O(huge) traversal.
   3. Through GraphQL, the [Error] reaches the [errors] array of a normal
      response instead of escaping the resolver. *)

let error_t =
  testable
    (fun ppf e ->
      Format.pp_print_string ppf (Kirin.Graphql_relay.connection_error_message e))
    ( = )

let connection_error list args =
  match Kirin.Graphql_relay.connection_from_list list args with
  | Ok _ -> failf "arguments were accepted"
  | Error e -> e

let after c = Kirin.Graphql_relay.get_args None (Some c) None None
let before c = Kirin.Graphql_relay.get_args None None None (Some c)
let abc = ["a"; "b"; "c"]

let test_relay_after_cursor_garbage_rejected () =
  check error_t "not base64"
    (Malformed_cursor "***not-base64***")
    (connection_error abc (after "***not-base64***"))

let test_relay_before_cursor_non_integer_rejected () =
  (* "abcd" is valid base64, but it does not decode to an integer. *)
  check error_t "not an integer" (Malformed_cursor "abcd")
    (connection_error abc (before "abcd"))

let test_relay_non_canonical_integer_rejected () =
  (* int_of_string reads all of these as 1; this module only issues "1". *)
  List.iter
    (fun text ->
      let c = Base64.encode_string text in
      check error_t text (Malformed_cursor c) (connection_error abc (after c)))
    ["0x1"; "+1"; "01"; "1_"]

let test_relay_cursor_out_of_range_rejected () =
  let c = Base64.encode_string (string_of_int 9_999_999) in
  check error_t "past the end" (Cursor_out_of_range 9_999_999)
    (connection_error abc (after c))

let test_relay_cursor_one_past_the_end_rejected () =
  (* Edges of a 3-element list have indices 0, 1, 2; no edge has 3. *)
  check error_t "index = length" (Cursor_out_of_range 3)
    (connection_error abc (before (Base64.encode_string "3")))

let test_relay_negative_cursor_rejected () =
  check error_t "negative index" (Cursor_out_of_range (-1))
    (connection_error abc (after (Base64.encode_string "-1")))

let test_relay_negative_first_and_last_rejected () =
  check error_t "first" (Negative_first (-1))
    (connection_error abc (Kirin.Graphql_relay.get_args (Some (-1)) None None None));
  check error_t "last" (Negative_last (-2))
    (connection_error abc (Kirin.Graphql_relay.get_args None None (Some (-2)) None))

let test_relay_issued_cursors_round_trip () =
  (* Every cursor the module hands out is accepted back, including the
     last one as [after] (empty next page) and as [before]. *)
  let conn = connection_ok abc (Kirin.Graphql_relay.get_args None None None None) in
  List.iteri
    (fun i (e : string Kirin.Graphql_relay.edge) ->
      let next = connection_ok abc (after e.cursor) in
      check int (Printf.sprintf "after edge %d" i) (2 - i) (List.length next.edges);
      let prev = connection_ok abc (before e.cursor) in
      check int (Printf.sprintf "before edge %d" i) i (List.length prev.edges))
    conn.edges

let test_relay_first_clamped_to_cap () =
  (* A million against the default cap of 1000, on a 5-element list: the
     page is bounded by the list, and the call returns at once. *)
  let users = ["a"; "b"; "c"; "d"; "e"] in
  let args = Kirin.Graphql_relay.get_args (Some 1_000_000) None None None in
  let conn = connection_ok users args in
  check int "edges count bounded by list size after cap" 5 (List.length conn.edges)

let test_relay_first_explicit_cap () =
  let users = ["a"; "b"; "c"; "d"; "e"] in
  let args = Kirin.Graphql_relay.get_args (Some 100) None None None in
  let conn = connection_ok ~max_page_size:2 users args in
  check int "explicit max_page_size clamps first to 2" 2 (List.length conn.edges)

let test_relay_last_explicit_cap () =
  let users = ["a"; "b"; "c"; "d"; "e"] in
  let args = Kirin.Graphql_relay.get_args None None (Some 100) None in
  let conn = connection_ok ~max_page_size:2 users args in
  check int "explicit max_page_size clamps last to 2" 2 (List.length conn.edges)

let test_relay_max_page_size_must_be_positive () =
  check_raises "max_page_size 0"
    (Invalid_argument
       "Graphql_relay.connection_from_list: max_page_size must be positive")
    (fun () ->
      ignore (Kirin.Graphql_relay.connection_from_list ~max_page_size:0 abc
                (Kirin.Graphql_relay.get_args None None None None)))

(* Schema with one connection field, resolved with [io_field] as the
   interface docs show. *)
let letters_schema () =
  let open Kirin.Graphql in
  let letter = obj "Letter" ~fields:[
    field "value" ~typ:(non_null string) ~args:Arg.[]
      ~resolve:(fun _ (s : string) -> s) ] in
  let letters, _ = Kirin.Graphql_relay.connection_definitions "Letter" letter in
  schema [
    io_field "letters" ~typ:(non_null letters)
      ~args:(Kirin.Graphql_relay.args ())
      ~resolve:(fun _ () first after last before ->
        Kirin.Graphql_relay.(
          connection_from_list abc (get_args first after last before)
          |> Result.map_error connection_error_message));
  ]

(* [letters] is non-null, so a field error nulls the whole [data] and the
   graphql library returns the response object as [Error]. Both shapes
   are GraphQL responses; a [`String] error is a parse failure. *)
let run_letters query =
  match Kirin.Graphql.execute (letters_schema ()) ~ctx:() ~query () with
  | Ok (`Response json) -> Yojson.Basic.to_string json
  | Ok (`Stream _) -> failf "unexpected stream"
  | Error (`String m) -> failf "execute failed: %s" m
  | Error json -> Yojson.Basic.to_string json
  | exception e -> failf "exception escaped the resolver: %s" (Printexc.to_string e)

let contains s sub =
  let n = String.length sub in
  let rec go i = i + n <= String.length s && (String.sub s i n = sub || go (i + 1)) in
  go 0

let test_relay_bad_cursor_is_a_graphql_error () =
  let body = run_letters {|{ letters(after: "garbage") { edges { cursor } } }|} in
  check bool "errors array" true (contains body {|"errors"|});
  check bool "message" true (contains body "invalid cursor: not issued by this server");
  check bool "client cursor not echoed" false (contains body "garbage")

let test_relay_good_query_has_no_errors () =
  let body = run_letters {|{ letters(first: 2) { edges { node { value } } } }|} in
  check bool "no errors" false (contains body {|"errors"|});
  check bool "first two" true (contains body {|"value":"a"|} && contains body {|"value":"b"|})

let cursor_and_cap_tests = [
  "garbage after-cursor rejected",       `Quick, test_relay_after_cursor_garbage_rejected;
  "non-integer before-cursor rejected",  `Quick, test_relay_before_cursor_non_integer_rejected;
  "non-canonical integer rejected",      `Quick, test_relay_non_canonical_integer_rejected;
  "out-of-range cursor rejected",        `Quick, test_relay_cursor_out_of_range_rejected;
  "cursor one past the end rejected",    `Quick, test_relay_cursor_one_past_the_end_rejected;
  "negative cursor rejected",            `Quick, test_relay_negative_cursor_rejected;
  "negative first and last rejected",    `Quick, test_relay_negative_first_and_last_rejected;
  "issued cursors round trip",           `Quick, test_relay_issued_cursors_round_trip;
  "first clamped to default cap",        `Quick, test_relay_first_clamped_to_cap;
  "explicit max_page_size clamps first", `Quick, test_relay_first_explicit_cap;
  "explicit max_page_size clamps last",  `Quick, test_relay_last_explicit_cap;
  "max_page_size must be positive",      `Quick, test_relay_max_page_size_must_be_positive;
  "bad cursor is a GraphQL error",       `Quick, test_relay_bad_cursor_is_a_graphql_error;
  "good query has no errors",            `Quick, test_relay_good_query_has_no_errors;
]

let () =
  run "GraphQL Relay" [
    "Global ID", global_id_tests;
    "Connection", connection_tests;
    "Backward Pagination", backward_tests;
    "Cursor + Page Cap", cursor_and_cap_tests;
  ]
