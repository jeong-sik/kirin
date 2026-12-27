(* How much a client may ask for in one request. *)

open Graphql_support

(* A user is a friend of himself, so a document can go on as long as it likes. A query has
   the same fields as a user. *)
let schema =
  let any = G.Arg.scalar "Any" ~coerce:(fun _ -> Ok ()) in
  let fields user =
    [ G.field "id" ~typ:(G.non_null G.int) ~args:G.Arg.[] ~resolve:(fun _ () -> 1);
      G.field "friend" ~typ:(G.non_null user) ~args:G.Arg.[] ~resolve:(fun _ () -> ());
      G.field "take" ~typ:(G.non_null G.int)
        ~args:G.Arg.[ arg "value" ~typ:any ]
        ~resolve:(fun _ () _ -> 1) ]
  in
  G.schema (fields (G.fix (fun recursive -> recursive.obj "User" ~fields)))

(* -- documents ----------------------------------------------------------------------------- *)

let list n f = String.concat " " (List.init n f)
let query fields = "{ " ^ fields ^ " }"

(* [n] fields next to each other, each with another name. *)
let names n = list n (Printf.sprintf "n%d: id")
let friend fields = "friend { " ^ fields ^ " }"
let in_fragments n fields = repeat n "... { " ^ fields ^ repeat n " }"
let in_friends n fields = repeat n "friend { " ^ fields ^ repeat n " }"
let in_lists n = repeat n "[" ^ "1" ^ repeat n "]"
let take value = "take(value: " ^ value ^ ")"

(* -- what happens to them ------------------------------------------------------------------ *)

let runs = "it runs"

let too_many =
  "The operation has more than 5000 fields and fragments, with its fragments written out"

let too_deep = "The operation has more than 200 fields and fragments inside each other"
let too_deep_value = "A value is nested deeper than 64 levels"

let too_many_values =
  "The arguments have more than 1000000 values, and a variable counts each time that it is used"

let outcome schema ?limits ?variables document =
  match G.execute schema ~ctx:() document ?limits ?variables with
  | `Assoc [ ("data", _) ] -> runs
  | `Assoc [ ("errors", `List [ `Assoc (("message", `String message) :: _) ]) ] -> message
  | other -> Alcotest.failf "another answer: %s" (to_text other)

let check_of schema ?limits ?variables name expected document =
  Alcotest.(check string) name expected (outcome schema ?limits ?variables document)

let check = check_of schema

(* -- the number of fields ------------------------------------------------------------------ *)

(* Each fragment has the next one twice, and the last one has a field. With the spreads
   that are 2, 5, 11, 23 and so on: 3,071 for ten steps, 6,143 for eleven. *)
let doubling steps =
  let fragment k =
    if k = 0 then "fragment f0 on Query { id }"
    else Printf.sprintf "fragment f%d on Query { ...f%d ...f%d }" k (k - 1) (k - 1)
  in
  Printf.sprintf "{ ...f%d } %s" steps (list (steps + 1) fragment)

let number () =
  check "as many fields as there may be" runs (query (names 5_000));
  check "one more" too_many (query (names 5_001));
  check "fragments that double" runs (doubling 10);
  check "once more" too_many (doubling 11);
  (* 2^150 fields. Nobody lives to see them counted. *)
  check "many times" too_many (doubling 150)

(* -- the work with them -------------------------------------------------------------------- *)

(* An error of a field has the names of all fields around it. *)
let long_names () =
  let document n = query (String.make 64_000 'a' ^ ": " ^ friend (names n)) in
  check "999 fields below a name of 64 KB" runs (document 999);
  check "one more"
    "The names of the fields are too long: an error of a field has those of all fields around it"
    (document 1_000)

let large_values () =
  let document n =
    "query ($v: Any) " ^ query (list n (fun i -> Printf.sprintf "a%d: " i ^ take "$v"))
  in
  let text = [ ("v", `String (String.make 1_000_000 'a')) ] in
  let numbers = [ ("v", `List (List.init 900_000 (fun _ -> `Int 1))) ] in
  check "a text of a megabyte for 63 fields" runs (document 63) ~variables:text;
  check "for one more" too_many_values (document 64) ~variables:text;
  check "900,000 numbers" runs (document 1) ~variables:numbers;
  check "twice" too_many_values (document 2) ~variables:numbers;
  (* The document is within its limit, and each field has the fragment. *)
  let in_a_fragment n =
    query (list n (Printf.sprintf "a%d: friend { ...f }"))
    ^ " fragment f on User { " ^ take ("[" ^ repeat 9_999 "1 " ^ "]") ^ " }"
  in
  check "10,000 values, a hundred times" runs (in_a_fragment 100);
  check "once more" too_many_values (in_a_fragment 101)

(* What is asked of a person has to fit to what is asked of a user, on each level. So 4,094
   fields are more than a million pairs. *)
let pairs () =
  let schema =
    let person : (_, [ `Person ]) G.abstract_typ =
      G.interface "Person" ~fields:(fun person ->
        [ G.abstract_field "friend" ~typ:person ~args:G.Arg.[] ])
    in
    let friend = G.field "friend" ~typ:person ~args:G.Arg.[] ~resolve:(fun _ () -> None) in
    let _user_as_person = G.add_type person (G.obj "User" ~fields:[ friend ]) in
    G.schema [ friend ]
  in
  let rec both level =
    if level = 0 then "__typename"
    else
      let friend = friend (both (level - 1)) in
      friend ^ " ... on User { " ^ friend ^ " }"
  in
  check_of schema "2,046 fields" runs (query (friend (both 9)));
  check_of schema "4,094 fields" "Too many fields have the same names in the answer"
    (query (friend (both 10)))

(* -- levels -------------------------------------------------------------------------------- *)

let levels () =
  check "fields" runs (query (in_friends 199 "id"));
  check "one more" too_deep (query (in_friends 200 "id"));
  check "fragments" runs (query (in_fragments 199 "id"));
  check "one more fragment" too_deep (query (in_fragments 200 "id"));
  check "lists" runs (query (take (in_lists 64)));
  check "one more list" too_deep_value (query (take (in_lists 65)));
  check "objects" too_deep_value (query (take (repeat 65 "{ a: " ^ "1" ^ repeat 65 " }")));
  check "in a directive" too_deep_value (query ("id @include(if: " ^ in_lists 65 ^ ")"));
  let document = "query ($v: Any) " ^ query (take "$v") in
  let json n = [ ("v", Yojson.Safe.from_string (in_lists n)) ] in
  check "a variable" runs document ~variables:(json 64);
  check "one more in a variable" too_deep_value document ~variables:(json 65);
  check "a default" too_deep_value
    ("query ($v: Any = " ^ in_lists 65 ^ ") " ^ query (take "$v"));
  check "a type" too_deep_value
    ("query ($v: " ^ repeat 65 "[" ^ "Int" ^ repeat 65 "]" ^ ") " ^ query (take "$v"))

(* The stack of a connection grows with the calls that are inside of each other, and never
   gets smaller. So it has to be enough for them that it is small. *)
let stack () =
  let words = 32 * 1024 (* 256 KiB *) in
  let settings = Gc.get () in
  Fun.protect ~finally:(fun () -> Gc.set settings) @@ fun () ->
  Gc.set { settings with Gc.stack_limit = words };
  Eio_mock.Backend.run @@ fun () ->
  check_answer schema "the deepest document that runs"
    (query (in_friends 199 (take (in_lists 64))))
    (data (repeat 199 {|{"friend":|} ^ {|{"take":1}|} ^ repeat 199 "}"));
  check "fragments" runs (query (in_fragments 199 "id"));
  check "300,000 fields" too_deep (repeat 300_000 "{a" ^ repeat 300_000 "}");
  check "150,000 fragments" too_deep
    ("{" ^ repeat 150_000 "...{" ^ "a" ^ repeat 150_000 "}" ^ "}");
  check "400,000 lists" too_deep_value (query (take (in_lists 400_000)))

(* -- texts that are no document ------------------------------------------------------------ *)

let unreadable () =
  let cannot = "A number or a text in the document cannot be read" in
  check "a number that is too large" cannot (query (take "99999999999999999999"));
  check "a text that does not end" cannot (query (take {|"a|}));
  check "an unknown escape sequence" cannot (query (take {|"\q"|}));
  (* GraphQL has these three. *)
  check "a character by its number" cannot (query (take {|"\u0041"|}));
  check "three quotes between three quotes" cannot (query (take {|"""a \""" b"""|}));
  check "a byte order mark" {|Line 1 col 2: Unexpected char: \239|} "\xef\xbb\xbf{ id }";
  check "bytes that are no character" "The document is not valid UTF-8" "{ id } # \xff";
  let with_comment bytes = "{ id } #" ^ String.make (bytes - 8) 'a' in
  check "a megabyte" runs (with_comment 1_000_000);
  check "one byte more" "The document has more than 1000000 bytes" (with_comment 1_000_001)

(* -- other limits -------------------------------------------------------------------------- *)

let of_the_application () =
  let check = check ~limits:{ G.default_limits with bytes = 40; fields = 3; nesting = 2 } in
  check "at the limits" runs "{ friend { id take } }";
  check "too long" "The document has more than 40 bytes" ("{ id } #" ^ String.make 40 'a');
  check "too many"
    "The operation has more than 3 fields and fragments, with its fragments written out"
    "{ id a: id b: id c: id }";
  check "too deep" "The operation has more than 2 fields and fragments inside each other"
    "{ friend { friend { id } } }"

(* -- arrays of requests -------------------------------------------------------------------- *)

let arrays () =
  let contexts = ref 0 and sum = ref 0 in
  let add =
    G.field "add" ~typ:(G.non_null G.int)
      ~args:G.Arg.[ arg "n" ~typ:(non_null int) ]
      ~resolve:(fun _ () n ->
        sum := !sum + n;
        !sum)
  in
  let ticks = G.subscription_field "ticks" ~typ:G.int ~args:G.Arg.[] ~resolve:(fun _ _ -> Ok ()) in
  let schema = G.schema [ add ] ~mutations:[ add ] ~subscriptions:[ ticks ] in
  let ask batch body =
    G.handler schema ~limits:{ G.default_limits with batch } ~context:(fun _ -> incr contexts)
      (Kirin.Request.make `POST "/" ~headers:[ ("Content-Type", "application/json") ] ~body)
  in
  let check name status expected response =
    Alcotest.(check int) name status (Kirin.Response.status_code response);
    Alcotest.(check string) name (compact expected) (Kirin.Response.body_to_string response)
  in
  let one = {|{"query": "mutation { add(n: 1) }"}|} in
  let array items = "[" ^ String.concat "," items ^ "]" in
  let refused name batch items why =
    check name 422 (refusal "BAD_REQUEST" why) (ask batch (array items))
  in
  refused "nobody said that arrays are fine" 0 [ one ]
    "This server takes one request at a time, and no array";
  refused "none" 2 [] "The array has no request";
  refused "too many" 2 [ one; one; one ] "An array can have at most 2 requests";
  Alcotest.(check (pair int int)) "nothing ran" (0, 0) (!contexts, !sum);
  let response =
    ask 5
      (array
         [ one; {|{"query": "{ nonsense }"}|}; "1";
           {|{"query": "mutation ($n: Int!) { add(n: $n) }", "variables": {"n": 5}}|};
           {|{"query": "subscription { ticks }"}|} ])
  in
  check "each answer is in its place" 200
    (array
       [ data {|{"add": 1}|};
         invalid "Query has no field nonsense";
         refusal "BAD_REQUEST" "A request has to be an object, with the document as query";
         data {|{"add": 6}|};
         refusal "BAD_REQUEST" "A subscription has many answers, and here is room for only one" ])
    response;
  Alcotest.(check (option string)) "as JSON" (Some "application/json; charset=utf-8")
    (Kirin.Response.header "content-type" response);
  Alcotest.(check int) "one context for all of them" 1 !contexts

let () =
  Alcotest.run "GraphQL, limits"
    [ ("fields", [ case "number" number ]);
      ( "work",
        [ case "long names" long_names; case "large values" large_values; case "pairs" pairs ] );
      ("depth", [ case "levels" levels; case "stack" stack ]);
      ("documents", [ case "unreadable" unreadable ]);
      ("the application", [ case "its own limits" of_the_application; case "arrays" arrays ]) ]
