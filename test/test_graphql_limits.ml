(* What a GraphQL document may ask of the server. The numbers are those that
   lib/graphql_document.mli promises. *)

module G = Kirin.Graphql

(* A user is a friend of himself, so a document can go on as long as it likes. A query has
   the same fields as a user. *)
let schema =
  let any = G.Arg.scalar "Any" ~coerce:(fun _ -> Ok ()) in
  let fields user =
    [ G.field "id" ~typ:(G.non_null G.int) ~args:G.Arg.[] ~resolve:(fun _ () -> 1);
      G.field "friend" ~typ:(G.non_null user) ~args:G.Arg.[] ~resolve:(fun _ () -> ());
      G.field "take" ~typ:(G.non_null G.int)
        ~args:G.Arg.[ arg "value" ~typ:(non_null any) ]
        ~resolve:(fun _ () () -> 1) ]
  in
  G.schema (fields (G.fix (fun { G.Schema.obj; _ } -> obj "User" ~fields)))

(* -- documents ------------------------------------------------------------------- *)

let repeat n text = String.concat "" (List.init n (fun _ -> text))
let list n f = String.concat " " (List.init n f)
let query fields = "{ " ^ fields ^ " }"

(* [n] fields next to each other, each with another name. *)
let names ?(prefix = "n") n = list n (Printf.sprintf "%s%d: id" prefix)
let friend fields = "friend { " ^ fields ^ " }"
let in_fragments n fields = repeat n "... { " ^ fields ^ repeat n " }"
let in_friends n fields = repeat n "friend { " ^ fields ^ repeat n " }"
let in_lists n = repeat n "[" ^ "1" ^ repeat n "]"
let take value = "take(value: " ^ value ^ ")"

(* -- what happens to them ------------------------------------------------------------ *)

let runs = "it runs"
let too_many = "The operation has more than 5000 fields and fragments, with its fragments written out"
let too_deep = "The operation has more than 200 fields and fragments inside each other"
let too_deep_value = "A value is nested deeper than 64 levels"

let too_much =
  "The operation is too much work: it has too many fields next to each other or in nested \
   fragments, or too large arguments"

let execute ?variables document = G.execute schema ~ctx:() ~query:document ?variables ()

let outcome ?variables document =
  match execute ?variables document with
  | Ok _ -> runs
  | Error (`Assoc [ ("errors", `List [ `Assoc [ ("message", `String message) ] ]) ]) -> message
  | Error other -> Alcotest.failf "another error: %s" (Yojson.Basic.to_string other)

let check ?variables name expected document =
  Alcotest.(check string) name expected (outcome ?variables document)

(* [document n] runs, and [document (n + 1)] is too much work. *)
let at_most ?variables n name document =
  check ?variables (Printf.sprintf "%s, %d" name n) runs (document n);
  check ?variables (Printf.sprintf "%s, %d" name (n + 1)) too_much (document (n + 1))

(* -- the number of fields --------------------------------------------------------------- *)

(* Each fragment has the next one twice, and the last one has a field. With the spreads
   that are 2, 5, 11, 23 and so on: 3,071 for ten steps, 6,143 for eleven. *)
let doubling steps =
  let fragment k =
    if k = 0 then "fragment f0 on query { id }"
    else Printf.sprintf "fragment f%d on query { ...f%d ...f%d }" k (k - 1) (k - 1)
  in
  Printf.sprintf "{ ...f%d } %s" steps (list (steps + 1) fragment)

let number () =
  check "as many fields as there may be" runs (query (names 5_000));
  check "one more" too_many (query (names 5_001));
  check "fragments that double" runs (doubling 10);
  check "once more" too_many (doubling 11);
  (* 2^150 fields. Nobody lives to see them counted. *)
  check "many times" too_many (doubling 150)

(* -- the work with them ------------------------------------------------------------------- *)

(* The library compares each name with all others next to it, again for every fragment
   around them, and again for each object of a list. *)
let names_next_to_each_other () =
  at_most 980 "below a field" (fun n -> query (friend (names n)));
  at_most 495 "in three fragments" (fun n -> query (friend (in_fragments 3 (names n))));
  at_most 405 "in five fragments" (fun n -> query (friend (in_fragments 5 (names n))));
  check "3,000 of the operation, in three fragments" runs (query (in_fragments 3 (names 3_000)));
  check "in 150 fragments" too_much (query (in_fragments 150 (names 3_000)));
  at_most 291 "names of 640 bytes" (fun n ->
      let name = Printf.sprintf "a%04d%s: id" in
      query (friend (list n (fun i -> name i (String.make 635 'a')))))

(* Two fields with one name are one, with all that is selected below them. *)
let sets_that_become_one () =
  at_most 13 "sets of 70 fields" (fun n ->
      let set i = friend (names 70 ~prefix:(Printf.sprintf "a%db" i)) in
      query (friend (list n set)));
  at_most 9 "a fragment in one place" (fun n ->
      query (friend (list n (fun _ -> "...f"))) ^ " fragment f on User { " ^ names 100 ^ " }")

let one_fragment_in_many_places () =
  at_most 38 "fields" (fun n ->
      query (friend (list n (Printf.sprintf "a%d: friend { ...f }")))
      ^ " fragment f on User { " ^ names 100 ^ " }")

(* The error of a field names all fields around it. *)
let below_a_long_name () =
  at_most 49 "fields" (fun n -> query (String.make 64_000 'a' ^ ": " ^ friend (names n)))

let large_values () =
  let text = String.make 1_000_000 'a' and numbers n = `List (List.init n (fun _ -> `Int 1)) in
  let use n = "query($v: Any) " ^ query (list n (fun i -> Printf.sprintf "a%d: " i ^ take "$v")) in
  let variable value = `Assoc [ ("v", value) ] in
  at_most 127 "a text in a variable" ~variables:(variable (`String text)) use;
  check "a list of 900,000 numbers" runs (use 1) ~variables:(variable (numbers 900_000));
  check "twice" too_much (use 2) ~variables:(variable (numbers 900_000));
  check "a directive goes through it too" too_much
    ("query($v: Any) " ^ query (list 100 (Printf.sprintf "a%d: id @include(if: $v)")))
    ~variables:(variable (numbers 10_000));
  (* A default is a part of the document, so it is shorter. *)
  let with_default =
    Printf.sprintf "query($v: Any = \"%s\") " (String.make 900_000 'a')
    ^ query (list 150 (fun i -> Printf.sprintf "a%d: " i ^ take "$v"))
  in
  check "a default" too_much with_default;
  check "a value in its place" runs with_default ~variables:(variable (`Int 1))

(* -- levels ----------------------------------------------------------------------------------- *)

let levels () =
  check "fields" runs (query (in_friends 199 "id"));
  check "one more" too_deep (query (in_friends 200 "id"));
  check "fragments" runs (query (in_fragments 199 "id"));
  check "one more fragment" too_deep (query (in_fragments 200 "id"));
  check "lists" runs (query (take (in_lists 64)));
  check "one more list" too_deep_value (query (take (in_lists 65)));
  check "objects" too_deep_value (query (take (repeat 65 "{ a: " ^ "1" ^ repeat 65 " }")));
  check "in a directive" too_deep_value (query ("id @include(if: " ^ in_lists 65 ^ ")"));
  check "a default" too_deep_value ("query($v: Any = " ^ in_lists 65 ^ ") " ^ query (take "$v"))

(* The stack of a connection grows with the calls that are inside of each other, and never
   gets smaller. So it has to be enough for them that it is small. *)
let stack () =
  let words = 32 * 1024 (* 256 KiB *) in
  let settings = Gc.get () in
  Fun.protect ~finally:(fun () -> Gc.set settings) @@ fun () ->
  Gc.set { settings with Gc.stack_limit = words };
  Eio_main.run @@ fun _ ->
  (match execute (query (in_friends 199 (take (in_lists 64)))) with
   | Ok (`Response data) ->
     Alcotest.(check string) "the deepest document that runs"
       (repeat 199 {|{"friend":|} ^ {|{"take":1}|} ^ repeat 199 "}")
       Yojson.Basic.(to_string (Util.member "data" data))
   | Ok (`Stream _) | Error _ -> Alcotest.fail "it does not run");
  check "fragments" runs (query (in_fragments 199 "id"));
  check "300,000 fields" too_deep (repeat 300_000 "{a" ^ repeat 300_000 "}");
  check "150,000 fragments" too_deep ("{" ^ repeat 150_000 "...{" ^ "a" ^ repeat 150_000 "}" ^ "}");
  check "400,000 lists" too_deep_value (query (take (in_lists 400_000)))

(* -- texts that are no document ------------------------------------------------------------------ *)

let unreadable () =
  let check name = check name "Parse error: a number or a text in it cannot be read" in
  check "a number that is too large" (query (take "99999999999999999999"));
  check "a text that does not end" (query (take {|"a|}));
  check "an unknown escape sequence" (query (take {|"\q"|}))

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "GraphQL limits"
    [ ("fields", [ case "number" number ]);
      ( "work",
        [ case "names next to each other" names_next_to_each_other;
          case "sets that become one" sets_that_become_one;
          case "one fragment in many places" one_fragment_in_many_places;
          case "below a long name" below_a_long_name;
          case "large values" large_values ] );
      ("depth", [ case "levels" levels; case "stack" stack ]);
      ("parser", [ case "unreadable" unreadable ]) ]
