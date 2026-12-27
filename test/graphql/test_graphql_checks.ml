(* What is wrong with a document is found before anything of it runs. *)

open Graphql_support

let runs = ref 0

let ran value =
  incr runs;
  value

(* -- the schema ---------------------------------------------------------------------------- *)

let units = [ G.enum_value "CM" ~value:1; G.enum_value "M" ~value:100 ]

let size =
  G.Arg.(
    obj "Size"
      ~fields:[ arg "width" ~typ:(non_null int); arg "unit" ~typ:(enum "Unit" ~values:units) ]
      ~coerce:(fun width _ -> width))

let anything = G.Arg.scalar "Anything" ~coerce:(fun _ -> Ok ())

let pet : (_, [ `Pet ]) G.abstract_typ =
  G.interface "Pet" ~fields:(fun _ ->
    [ G.abstract_field "name" ~typ:(G.non_null G.string) ~args:G.Arg.[] ])

let name = G.field "name" ~typ:(G.non_null G.string) ~args:G.Arg.[] ~resolve:(fun _ () -> ran "x")

let cat =
  G.obj "Cat"
    ~fields:
      [ name;
        G.field "lives" ~typ:G.int
          ~args:G.Arg.[ arg "in" ~typ:size ]
          ~resolve:(fun _ () _ -> ran (Some 7)) ]

let dog =
  G.obj "Dog"
    ~fields:[ name; G.field "age" ~typ:G.int ~args:G.Arg.[] ~resolve:(fun _ () -> ran (Some 3)) ]

let user = G.obj "User" ~fields:[ name ]
let found : (_, [ `Found ]) G.abstract_typ = G.union "Found"
let cat_as_pet = G.add_type pet cat
let _dog_as_pet = G.add_type pet dog
let cat_as_found = G.add_type found cat
let _user_as_found = G.add_type found user

let schema =
  G.schema
    [ G.field "pet" ~typ:pet
        ~args:G.Arg.[ arg "id" ~typ:(non_null id); arg "size" ~typ:size ]
        ~resolve:(fun _ () _ _ -> ran (Some (cat_as_pet ())));
      G.field "cat" ~typ:cat ~args:G.Arg.[] ~resolve:(fun _ () -> ran (Some ()));
      G.field "user" ~typ:user ~args:G.Arg.[] ~resolve:(fun _ () -> ran (Some ()));
      G.field "found" ~typ:found ~args:G.Arg.[]
        ~resolve:(fun _ () -> ran (Some (cat_as_found ())));
      G.field "sum" ~typ:G.int
        ~args:G.Arg.[ arg "of" ~typ:(non_null (list (non_null int))) ]
        ~resolve:(fun _ () numbers -> ran (Some (List.fold_left ( + ) 0 numbers)));
      G.field "take" ~typ:G.int
        ~args:G.Arg.[ arg "value" ~typ:anything ]
        ~resolve:(fun _ () _ -> ran (Some 1)) ]
    ~mutations:
      [ G.field "transfer" ~typ:(G.non_null G.int)
          ~args:G.Arg.[ arg "amount" ~typ:(non_null int); arg' "times" ~typ:int ~default:(`Int 1) ]
          ~resolve:(fun _ () amount times -> ran (amount * times)) ]

(* -- refused ------------------------------------------------------------------------------- *)

let refused code cases () =
  List.iter
    (fun (document, given, message) ->
      runs := 0;
      check_answer schema document document ~given (refusal code message);
      Alcotest.(check int) (document ^ ", nothing ran") 0 !runs)
    cases

let invalid cases =
  let without_variables (document, message) = (document, "{}", message) in
  refused "GRAPHQL_VALIDATION_FAILED" (List.map without_variables cases)

let fields =
  invalid
    [ ("mutation { transfer(amount: 5) nonsense }", "Mutation has no field nonsense");
      ("{ user { name nonsense } }", "User has no field nonsense");
      ("{ user { ... { nonsense } } }", "User has no field nonsense");
      ("{ user { nonsense @skip(if: true) } }", "User has no field nonsense");
      ({|{ pet(id: "1") { lives } }|}, "Pet has no field lives");
      ("{ found { name } }", "Found has no field name");
      ("{ user { name { x } } }", "User.name is a String!, which has no fields");
      ("{ user }", "Query.user is a User, so the document has to say which of its fields it wants")
    ]

let arguments =
  let draw = Printf.sprintf {|{ pet(id: "1", size: %s) { name } }|} in
  invalid
    [ ({|{ pet(id: "1", name: "a") { name } }|}, "Query.pet has no argument name");
      ({|{ pet(id: "1", id: "2") { name } }|}, "There are two values for id");
      ("mutation { transfer }", "The argument amount of Mutation.transfer is required");
      ( "mutation { transfer(amount: null) }",
        "The argument amount of Mutation.transfer must not be null" );
      ( {|mutation { transfer(amount: "5") }|},
        "The argument amount of Mutation.transfer is not a valid Int: found a text" );
      ( "mutation { transfer(amount: 1.5) }",
        "The argument amount of Mutation.transfer is not a valid Int: found 1.5" );
      ( "mutation { transfer(amount: 2147483648) }",
        "The argument amount of Mutation.transfer is not a valid Int: 2147483648 needs more than \
         32 bits" );
      ( "mutation { transfer(amount: 1, times: null) }",
        "The argument times of Mutation.transfer must not be null" );
      (draw "{}", "The argument size.width of Query.pet is required");
      (draw "{width: 1, height: 2}", {|The argument size of Query.pet has no field "height"|});
      (draw "{width: 1, width: 2}", "There are two values for width");
      ( draw {|{width: 1, unit: "CM"}|},
        "The argument size.unit of Query.pet is not a valid Unit: found a text" );
      ( draw "{width: 1, unit: KM}",
        {|The argument size.unit of Query.pet is not a valid Unit: it has no value "KM"|} );
      (draw "[1, 2]", "The argument size of Query.pet is not a valid Size: found a list");
      ( {|{ sum(of: [1, "2"]) }|},
        "The argument of[1] of Query.sum is not a valid Int: found a text" );
      ("{ sum(of: [1, null]) }", "The argument of[1] of Query.sum must not be null") ]

let directives =
  invalid
    [ ("{ user @nonsense { name } }", "There is no directive @nonsense");
      ("{ user @skip { name } }", "The argument if of @skip is required");
      ( "{ user @skip(if: 1) { name } }",
        "The argument if of @skip is not a valid Boolean: found 1" );
      ("{ user @skip(if: true, x: 1) { name } }", "@skip has no argument x");
      ( "{ user @skip(if: false) @skip(if: false) { name } }",
        "The directive @skip is there twice" );
      ( "query @skip(if: true) { user { name } }",
        "The directive @skip cannot stand at an operation" );
      ( "{ user { ...f } } fragment f on User @include(if: true) { name }",
        "The directive @include cannot stand at the fragment f" ) ]

let fragments =
  invalid
    [ ("{ user { ...f } }", "There is no fragment f");
      ("{ user { ...f } } fragment f on User { name ...f }", "The fragment f contains itself");
      ( "{ user { ...f } } fragment f on User { ...g } fragment g on User { ... { ...f } }",
        "The fragment f contains itself" );
      ( "{ user { ...f } } fragment f on User { name } fragment f on Cat { name }",
        "Several fragments are named f" );
      ( "{ user { ... on Nonsense { name } } }",
        "A fragment is on Nonsense, which is no type with fields" );
      ( "{ user { ... on Size { width } } }",
        "A fragment is on Size, which is no type with fields" );
      ("{ user { ... on Cat { name } } }", "A fragment is on Cat, and a User is never that");
      ("{ user { ... on Pet { name } } }", "A fragment is on Pet, and a User is never that") ]

let variables =
  let pet kind = Printf.sprintf "query ($v: %s) { pet(id: $v) { name } }" kind in
  let sum kind = Printf.sprintf "query ($v: %s) { sum(of: $v) }" kind in
  let not_expected kind expected =
    Printf.sprintf "The variable $v is a %s, but %s is expected where it is used" kind expected
  in
  invalid
    [ ("{ pet(id: $v) { name } }", "The variable $v is not defined");
      ("{ user @skip(if: $v) { name } }", "The variable $v is not defined");
      ({|{ pet(id: "1", size: {width: $v}) { name } }|}, "The variable $v is not defined");
      ("{ take(value: {a: [$v]}) }", "The variable $v is not defined");
      (pet "Int = 1", not_expected "Int" "ID!");
      (pet "ID", not_expected "ID" "ID!");
      (pet "ID = null", not_expected "ID" "ID!");
      (sum "Int = 1", not_expected "Int" "[Int!]!");
      (sum "[Int] = []", not_expected "[Int]" "[Int!]!");
      ("query ($v: Int) { sum(of: [$v]) }", not_expected "Int" "Int!");
      ( {|query ($v: Float = 1) { pet(id: "1", size: {width: $v}) { name } }|},
        not_expected "Float" "Int!" );
      ( "query ($v: Nonsense) { user { name } }",
        "The variable $v has the type Nonsense, which no argument has" );
      ( "query ($v: User) { user { name } }",
        "The variable $v has the type User, which no argument has" );
      (pet "ID!!", "The variable $v has the type ID!!, which no argument has");
      ("query ($v: Int, $v: Int) { user { name } }", "Several variables are named $v");
      ( {|query ($v: Int = "a") { user { name } }|},
        "The default of $v is not a valid Int: found a text" );
      ( "query ($v: Size = {width: null}) { user { name } }",
        "The default of $v.width must not be null" ) ]

let values_of_variables =
  let pet = {|query ($v: Size!) { pet(id: "1", size: $v) { name } }|} in
  refused "BAD_USER_INPUT"
    [ (pet, "{}", "The variable $v is required");
      (pet, {|{"v": null}|}, "The variable $v must not be null");
      (pet, {|{"v": 1}|}, "The variable $v is not a valid Size: found 1");
      (pet, {|{"v": {"width": "1"}}|}, "The variable $v.width is not a valid Int: found a text");
      (pet, {|{"v": {"width": 1.5}}|}, "The variable $v.width is not a valid Int: found 1.5");
      ( pet,
        {|{"v": {"width": 1, "unit": "KM"}}|},
        {|The variable $v.unit is not a valid Unit: it has no value "KM"|} );
      ( pet,
        {|{"v": {"width": 1, "height": 2}}|},
        {|The variable $v has no field "height"|} );
      ( "query ($v: [Int!]!) { sum(of: $v) }",
        {|{"v": [1, 2, null]}|},
        "The variable $v[2] must not be null" ) ]

let two_values () =
  let answer =
    G.execute schema ~ctx:() "query ($v: Int) { take(value: $v) }"
      ~variables:[ ("v", `Int 1); ("v", `Int 2) ]
  in
  check_json "a variable" (refusal "BAD_USER_INPUT" "The variable $v has two values") answer

(* A variable that is null fits its own type, and not the place where it is. *)
let null_in_its_place =
  refused "GRAPHQL_VALIDATION_FAILED"
    [ ( "mutation ($v: Int) { transfer(amount: 1, times: $v) }",
        {|{"v": null}|},
        "The argument times of Mutation.transfer must not be null" );
      ( "query ($v: Int = 1) { sum(of: [$v]) }",
        {|{"v": null}|},
        "The argument of[0] of Query.sum must not be null" ) ]

let both_are_x one other =
  Printf.sprintf
    "The fields %s and %s would both be x in the answer: one of them needs another alias" one other

let one_name_for_two =
  let other = both_are_x "name" "lives" in
  let arguments = "The field pet is there with different arguments: one of them needs an alias" in
  invalid
    [ ("{ x: user { name } x: cat { name } }", both_are_x "user" "cat");
      ({|{ pet(id: "1") { name } pet(id: "2") { name } }|}, arguments);
      ({|{ pet(id: "1") { name } ... { pet(id: "1", size: {width: 1}) { name } } }|}, arguments);
      ({|query ($v: ID = "1") { pet(id: "1") { name } pet(id: $v) { name } }|}, arguments);
      ("{ cat { x: name x: lives } }", other);
      ("{ cat { x: name } cat { ... on Pet { ... on Cat { x: lives } } } }", other);
      ({|{ pet(id: "1") { x: name ... on Cat { x: lives } } }|}, other);
      ("{ cat { ...f x: lives } } fragment f on Cat { x: name }", other) ]

let operations =
  let two = "query a { user { name } } mutation b { transfer(amount: 1) }" in
  refused "OPERATION_RESOLUTION_FAILURE"
    [ ("fragment f on User { name }", "{}", "The document has no operation");
      (two, "{}", "The document has several operations, so operationName has to say which") ]

let named_operations () =
  let check name document message =
    runs := 0;
    check_answer schema name document ~operation_name:"b"
      (refusal "OPERATION_RESOLUTION_FAILURE" message);
    Alcotest.(check int) (name ^ ", nothing ran") 0 !runs
  in
  check "another name" "query a { user { name } }" "The document has no operation of this name";
  check "no name" "{ user { name } }" "The document has no operation of this name";
  check "one name for two" "query b { user { name } } mutation b { transfer(amount: 1) }"
    "Several operations are named b"

let not_there () =
  let small = G.schema [ name ] in
  let check document message =
    check_answer small document document (refusal "GRAPHQL_VALIDATION_FAILED" message)
  in
  check "mutation { name }" "This server has no mutations";
  check "subscription { name }" "This server has no subscriptions"

(* -- accepted ------------------------------------------------------------------------------ *)

let accepted () =
  List.iter
    (fun (document, given, expected) ->
      check_answer schema document document ~given (data expected))
    [ ( {|{ pet(id: "1", size: {width: 1, unit: M}) { name }
           pet(size: {unit: M, width: 1}, id: "1") { __typename } }|},
        "{}", {|{"pet": {"name": "x", "__typename": "Cat"}}|} );
      (* A pet is a cat or a dog, never both. *)
      ( {|{ pet(id: "1") { ... on Cat { x: lives } ... on Dog { x: age } } }|},
        "{}", {|{"pet": {"x": 7}}|} );
      ( "{ cat { ... on Pet { name } ... on Found { ... on Cat { lives } } } }",
        "{}", {|{"cat": {"name": "x", "lives": 7}}|} );
      ( "query ($v: [Int!] = [1, 2]) { sum(of: $v) }", "{}", {|{"sum": 3}|} );
      ( "query ($v: Int!) { sum(of: [1, $v]) }", {|{"v": 5}|}, {|{"sum": 6}|} );
      ( "mutation ($v: Int) { transfer(amount: 5, times: $v) }", "{}", {|{"transfer": 5}|} );
      ( "query ($v: Int) { take(value: {a: [$v, RED]}) }", "{}", {|{"take": 1}|} );
      (* Neither is an error here: see "What is not checked" in docs/API.md. *)
      ( "query ($v: Int) { user { name } } fragment f on Nonsense { x }",
        "{}", {|{"user": {"name": "x"}}|} ) ]

(* The owner is asked for in three places, and only two of them can meet for one pet. *)
let below_objects () =
  let owner =
    G.obj "Owner"
      ~fields:
        (List.map
           (fun name -> G.field name ~typ:G.string ~args:G.Arg.[] ~resolve:(fun _ () -> Some name))
           [ "a"; "b"; "c" ])
  in
  let owned = G.field "owner" ~typ:owner ~args:G.Arg.[] ~resolve:(fun _ () -> Some ()) in
  let pet : (_, [ `Pet ]) G.abstract_typ =
    G.interface "Pet" ~fields:(fun _ -> [ G.abstract_field "owner" ~typ:owner ~args:G.Arg.[] ])
  in
  let cat_as_pet = G.add_type pet (G.obj "Cat" ~fields:[ owned ]) in
  let _dog_as_pet = G.add_type pet (G.obj "Dog" ~fields:[ owned ]) in
  let schema =
    G.schema [ G.field "pet" ~typ:pet ~args:G.Arg.[] ~resolve:(fun _ () -> Some (cat_as_pet ())) ]
  in
  check_answer schema "for a cat or for a dog"
    "{ pet { owner { a } ... on Cat { owner { x: b } } ... on Dog { owner { x: c } } } }"
    (data {|{"pet": {"owner": {"a": "a", "x": "b"}}}|});
  check_answer schema "for a cat and for all"
    "{ pet { owner { x: a } ... on Dog { owner { x: c } } } }"
    (Graphql_support.invalid (both_are_x "a" "c"))

let () =
  Alcotest.run "GraphQL, checks"
    [ ( "refused",
        [ case "fields" fields;
          case "arguments" arguments;
          case "directives" directives;
          case "fragments" fragments;
          case "variables" variables;
          case "values of variables" values_of_variables;
          case "two values" two_values;
          case "null in its place" null_in_its_place;
          case "one name for two fields" one_name_for_two;
          case "operations" operations;
          case "named operations" named_operations;
          case "what the server does not have" not_there ] );
      ("accepted", [ case "documents" accepted; case "below objects" below_objects ]) ]
