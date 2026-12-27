(* What a client sees of a failure, and what the log says about it. *)

open Graphql_support

let field name typ resolve = G.field name ~typ ~args:G.Arg.[] ~resolve:(fun _ () -> resolve ())
let other = field "other" G.string (fun () -> Some "here")

(* -- resolvers ----------------------------------------------------------------------------- *)

type row = Fits | Is_late | Breaks

let late = G.error "Come back later" ~code:"LATE" ~extensions:[ ("seconds", `Int 3) ]

let row =
  G.obj "Row"
    ~fields:
      [ G.field "kind" ~typ:(G.non_null G.string) ~args:G.Arg.[] ~resolve:(fun _ _ -> "row");
        G.io_field "value" ~typ:(G.non_null G.int) ~args:G.Arg.[] ~resolve:(fun _ row ->
          match row with
          | Fits -> Ok 1
          | Is_late -> Error late
          | Breaks -> failwith "a secret") ]

let is_late path =
  let extensions = {|{"code": "LATE", "seconds": 3}|} in
  Printf.sprintf {|{"message": "Come back later", "path": %s, "extensions": %s}|} path extensions

let table =
  let rows = [ Fits; Is_late; Breaks; Fits ] in
  G.schema
    [ field "rows" (G.list row) (fun () -> Some (List.map Option.some rows));
      field "all" (G.list (G.non_null row)) (fun () -> Some rows);
      field "broken" (G.non_null row) (fun () -> Breaks);
      G.io_field "late" ~typ:G.int ~args:G.Arg.[] ~resolve:(fun _ () -> Error late);
      field "raises" G.int (fun () -> failwith "a secret");
      other ]

let secret field = Printf.sprintf {|GraphQL: %s failed: Failure("a secret")|} field

let resolvers () =
  let check name document expected log =
    let said = messages_of (fun () -> check_answer table name document expected) in
    Alcotest.(check (list string)) (name ^ ", the log") log said
  in
  check "an error" "{ late other }"
    (partial [ is_late {|["late"]|} ] {|{"late": null, "other": "here"}|})
    [];
  check "an exception" "{ x: raises other }"
    (partial [ internal {|["x"]|} ] {|{"x": null, "other": "here"}|})
    [ secret "Query.raises" ];
  check "objects that may be null" "{ rows { kind value } }"
    (partial
       [ is_late {|["rows", 1, "value"]|}; internal {|["rows", 2, "value"]|} ]
       {|{"rows": [{"kind": "row", "value": 1}, null, null, {"kind": "row", "value": 1}]}|})
    [ secret "Row.value" ];
  (* The third row is not looked at any more: nobody would see it. *)
  check "objects that may not" "{ all { value } other }"
    (partial [ is_late {|["all", 1, "value"]|} ] {|{"all": null, "other": "here"}|})
    [];
  check "nothing around it may be null" "{ other broken { value } }"
    (partial [ internal {|["broken", "value"]|} ] "null")
    [ secret "Row.value" ]

let errors () =
  let answer_of error =
    let schema =
      G.schema [ G.io_field "x" ~typ:G.int ~args:G.Arg.[] ~resolve:(fun _ () -> Error error) ]
    in
    execute schema "{ x }"
  in
  check_json "no code" (partial [ error "no" ~path:{|["x"]|} ] {|{"x": null}|})
    (answer_of (G.error "no"));
  check_json "one code"
    (partial [ error "no" ~path:{|["x"]|} ~code:"A" ] {|{"x": null}|})
    (answer_of (G.error "no" ~code:"A" ~extensions:[ ("code", `String "B") ]))

let backtrace () =
  let before = Printexc.backtrace_status () in
  Printexc.record_backtrace true;
  Fun.protect ~finally:(fun () -> Printexc.record_backtrace before) @@ fun () ->
  match
    Test_served.entries_of (fun () -> ignore (execute table "{ raises }" : Yojson.Safe.t))
  with
  | [ { level = Error; backtrace = Some _; _ } ] -> ()
  | entries -> Alcotest.failf "%d entries, or no backtrace" (List.length entries)

(* -- values -------------------------------------------------------------------------------- *)

(* To the compiler, the value of one union can look like that of another one. *)
let foreign () =
  let named name = G.obj name ~fields:[ field "x" G.int (fun () -> None) ] in
  let pet = G.union "Pet" and vehicle = G.union "Vehicle" in
  let cat_as_pet = G.add_type pet (named "Cat") in
  let _car_as_vehicle = G.add_type vehicle (named "Car") in
  field "foreign" vehicle (fun () -> Some (cat_as_pet ()))

let values () =
  let value name typ value = field name typ (fun () -> Some value) in
  let color = G.enum "Color" ~values:[ G.enum_value "RED" ~value:`Red ] in
  let empty = G.scalar "Empty" ~coerce:(fun () -> `Null) in
  let deep = G.scalar "Deep" ~coerce:(fun number -> `Assoc [ ("a", `List [ `Float number ]) ]) in
  let raising = G.scalar "Raising" ~coerce:(fun () -> failwith "a secret") in
  let schema =
    G.schema
      [ value "large" G.int 0x8000_0000;
        value "nan" G.float Float.nan;
        value "text" G.string "\xff";
        value "id" G.id "\xff";
        value "color" color `Green;
        value "empty" empty ();
        value "deep" deep Float.infinity;
        value "raising" raising ();
        foreign ();
        other ]
  in
  let check ?(below = "") name why =
    let said =
      messages_of (fun () ->
        check_answer schema name
          (Printf.sprintf "{ %s %s other }" name below)
          (partial
             [ internal (Printf.sprintf {|["%s"]|} name) ]
             (Printf.sprintf {|{"%s": null, "other": "here"}|} name)))
    in
    Alcotest.(check (list string)) (name ^ ", the log") [ "GraphQL: " ^ why ] said
  in
  let does_not_fit name why =
    Printf.sprintf "the value of Query.%s does not fit its type: %s" name why
  in
  let check_value ?below name why = check ?below name (does_not_fit name why) in
  check_value "large" "2147483648 needs more than the 32 bits of an Int";
  check_value "nan" "JSON has no nan";
  check_value "text" "a text is not valid UTF-8";
  check_value "id" "a text is not valid UTF-8";
  check_value "color" "Color has no name for it";
  check_value "empty" "it is written as null";
  check_value "deep" "JSON has no inf";
  check_value "foreign" "Cat is not one of Vehicle" ~below:"{ __typename }";
  check "raising" {|the type of Query.raising failed: Failure("a secret")|}

(* -- the functions of argument types ------------------------------------------------------- *)

let argument_types () =
  let runs = ref 0 in
  let take name typ =
    G.field name ~typ:G.int
      ~args:G.Arg.[ arg "value" ~typ ]
      ~resolve:(fun _ () _ ->
        incr runs;
        Some 1)
  in
  let calls = ref 0 in
  let moody _ =
    incr calls;
    if !calls = 1 then Ok () else Error "is not what it was"
  in
  let schema =
    G.schema
      [ take "raising" (G.Arg.scalar "Raising" ~coerce:(fun _ -> failwith "a secret"));
        take "moody" (G.Arg.scalar "Moody" ~coerce:moody) ]
  in
  let check name ?given document expected log =
    let said = messages_of (fun () -> check_answer schema name ?given document expected) in
    Alcotest.(check (list string)) (name ^ ", the log") [ log ] said;
    Alcotest.(check int) (name ^ ", nothing ran") 0 !runs
  in
  let refused = refusal "INTERNAL_SERVER_ERROR" "Internal server error" in
  check "in the document" "{ raising(value: 1) }" refused
    (secret "a type of the arguments of Query.raising");
  check "in a variable" "query ($v: Raising) { raising(value: $v) }" ~given:{|{"v": 1}|} refused
    (secret "the type of $v");
  check "one that has changed its mind" "{ moody(value: 1) }"
    (partial [ internal {|["moody"]|} ] {|{"moody": null}|})
    ({|GraphQL: the type of an argument of Query.moody failed: Failure("value was accepted |}
     ^ {|before, and now is not a valid Moody: is not what it was")|})

(* -- cancellation -------------------------------------------------------------------------- *)

let cancelled () =
  let ran_after_it = ref false and answered = ref false in
  let schema =
    G.schema
      [ field "wait" G.int (fun () -> Eio.Fiber.await_cancel ());
        field "later" G.int (fun () ->
          ran_after_it := true;
          None) ]
  in
  let said =
    messages_of (fun () ->
      Eio_mock.Backend.run @@ fun () ->
      Eio.Fiber.first
        (fun () ->
          ignore (execute schema "{ wait later }" : Yojson.Safe.t);
          answered := true)
        Eio.Fiber.yield)
  in
  Alcotest.(check (list string)) "it is no failure" [] said;
  Alcotest.(check (pair bool bool)) "nothing goes on" (false, false) (!ran_after_it, !answered)

(* When something of its own was cancelled, the resolver has failed like any other. *)
let cancelled_inside () =
  let schema =
    G.schema [ field "x" G.int (fun () -> raise (Eio.Cancel.Cancelled Exit)); other ]
  in
  let said =
    messages_of (fun () ->
      Eio_mock.Backend.run @@ fun () ->
      check_answer schema "the others go on" "{ x other }"
        (partial [ internal {|["x"]|} ] {|{"x": null, "other": "here"}|}))
  in
  Alcotest.(check int) "the log" 1 (List.length said)

let () =
  Alcotest.run "GraphQL, failures"
    [ ( "resolvers",
        [ case "what is null" resolvers; case "codes" errors; case "backtrace" backtrace ] );
      ("types", [ case "values" values; case "arguments" argument_types ]);
      ( "cancellation",
        [ case "of the request" cancelled; case "inside of a resolver" cancelled_inside ] ) ]
