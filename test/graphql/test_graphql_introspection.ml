(* What a tool finds out about a schema. *)

open Graphql_support

let int ?deprecated name =
  G.field name ?deprecated ~typ:G.int ~args:G.Arg.[] ~resolve:(fun _ () -> None)

let size =
  G.Arg.(
    obj "Size" ~doc:"In centimetres"
      ~fields:[ arg "width" ~typ:(non_null int) ~doc:"From left to right"; arg "height" ~typ:int ]
      ~coerce:(fun _ _ -> ()))

let color =
  G.enum "Color"
    ~values:
      [ G.enum_value "RED" ~value:1 ~doc:"Like a fox";
        G.enum_value "BLUE" ~value:2 ~deprecated:"There is none" ]

let schema =
  let pet : (_, [ `Pet ]) G.abstract_typ =
    G.interface "Pet" ~fields:(fun _ ->
      [ G.abstract_field "color" ~typ:color ~args:G.Arg.[] ~deprecated:"Look at it" ])
  in
  let cat =
    G.obj "Cat" ~doc:"It sleeps"
      ~fields:
        [ G.field "color" ~typ:color ~args:G.Arg.[] ~resolve:(fun _ () -> None);
          int "lives";
          int "age" ~deprecated:"Nobody knows" ]
  in
  let found : (_, [ `Found ]) G.abstract_typ = G.union "Found" in
  let cat_as_pet = G.add_type pet cat in
  let _cat_as_found = G.add_type found cat in
  G.schema
    [ G.field "pets" ~doc:"All of them"
        ~typ:(G.non_null (G.list (G.non_null pet)))
        ~args:
          G.Arg.
            [ arg' "size" ~typ:size
                ~default:(`Assoc [ ("width", `Int 1); ("height", `Null) ]);
              arg "name" ~typ:string ~doc:"Or a part of it" ]
        ~resolve:(fun _ () () _ -> [ cat_as_pet () ]);
      G.field "found" ~typ:found ~args:G.Arg.[] ~resolve:(fun _ () -> None) ]

let check = check_answer schema

let check_type name kind selection expected =
  check
    (Printf.sprintf "%s { %s }" name selection)
    (Printf.sprintf {|{ __type(name: "%s") { kind %s } }|} name selection)
    (data (Printf.sprintf {|{"__type": {"kind": "%s", %s}}|} kind expected))

let types () =
  check_type "Query" "OBJECT"
    "name description interfaces { name } fields {
       name description isDeprecated type { kind name ofType { kind name ofType { kind name
       ofType { kind name ofType { name } } } } } }"
    {|"name": "Query", "description": null, "interfaces": [], "fields": [
        {"name": "pets", "description": "All of them", "isDeprecated": false,
         "type": {"kind": "NON_NULL", "name": null, "ofType": {"kind": "LIST", "name": null,
           "ofType": {"kind": "NON_NULL", "name": null,
             "ofType": {"kind": "INTERFACE", "name": "Pet", "ofType": null}}}}},
        {"name": "found", "description": null, "isDeprecated": false,
         "type": {"kind": "UNION", "name": "Found", "ofType": null}}]|};
  check_type "Query" "OBJECT"
    "fields { args { name description defaultValue type { name kind } } }"
    {|"fields": [
        {"args": [{"name": "size", "description": null, "defaultValue": "{width: 1, height: null}",
                   "type": {"name": null, "kind": "NON_NULL"}},
                  {"name": "name", "description": "Or a part of it", "defaultValue": null,
                   "type": {"name": "String", "kind": "SCALAR"}}]},
        {"args": []}]|};
  check_type "Cat" "OBJECT"
    "description interfaces { name } possibleTypes { name } inputFields { name }
     enumValues { name }"
    {|"description": "It sleeps", "interfaces": [{"name": "Pet"}], "possibleTypes": null,
      "inputFields": null, "enumValues": null|};
  check_type "Pet" "INTERFACE" "possibleTypes { name } interfaces { name }"
    {|"possibleTypes": [{"name": "Cat"}], "interfaces": []|};
  check_type "Found" "UNION" "possibleTypes { name } interfaces { name } fields { name }"
    {|"possibleTypes": [{"name": "Cat"}], "interfaces": null, "fields": null|};
  check_type "Size" "INPUT_OBJECT"
    "description isOneOf fields { name } inputFields { name description type { kind } }"
    {|"description": "In centimetres", "isOneOf": false, "fields": null, "inputFields": [
        {"name": "width", "description": "From left to right", "type": {"kind": "NON_NULL"}},
        {"name": "height", "description": null, "type": {"kind": "SCALAR"}}]|};
  check_type "Int" "SCALAR" "fields { name } isOneOf specifiedByURL"
    {|"fields": null, "isOneOf": null, "specifiedByURL": null|};
  check "a type that is not there" {|{ __type(name: "Dog") { name } }|}
    (data {|{"__type": null}|});
  check "the types of the introspection are there too"
    {|{ __type(name: "__TypeKind") { enumValues { name } } }|}
    (data
       {|{"__type": {"enumValues": [{"name": "SCALAR"}, {"name": "OBJECT"}, {"name": "INTERFACE"},
          {"name": "UNION"}, {"name": "ENUM"}, {"name": "INPUT_OBJECT"}, {"name": "LIST"},
          {"name": "NON_NULL"}]}}|})

(* They are there only for those who ask for them. *)
let deprecated () =
  check_type "Cat" "OBJECT"
    "fields { name } all: fields(includeDeprecated: true) { name deprecationReason }"
    {|"fields": [{"name": "color"}, {"name": "lives"}],
      "all": [{"name": "color", "deprecationReason": null},
              {"name": "lives", "deprecationReason": null},
              {"name": "age", "deprecationReason": "Nobody knows"}]|};
  check_type "Pet" "INTERFACE"
    "fields { name } all: fields(includeDeprecated: true) { isDeprecated }"
    {|"fields": [], "all": [{"isDeprecated": true}]|};
  check_type "Color" "ENUM"
    "enumValues { name description } all: enumValues(includeDeprecated: true) {
       name isDeprecated deprecationReason }"
    {|"enumValues": [{"name": "RED", "description": "Like a fox"}],
      "all": [{"name": "RED", "isDeprecated": false, "deprecationReason": null},
              {"name": "BLUE", "isDeprecated": true, "deprecationReason": "There is none"}]|}

let whole_schema () =
  let subscription =
    G.subscription_field "c" ~typ:G.int ~args:G.Arg.[] ~resolve:(fun _ _ -> Ok ())
  in
  let roots =
    "{ __schema { queryType { name } mutationType { name } subscriptionType { name } } }"
  in
  check_answer (G.schema [ int "a" ]) "only queries" roots
    (data
       {|{"__schema": {"queryType": {"name": "Query"}, "mutationType": null,
                       "subscriptionType": null}}|});
  let schema = G.schema [ int "a" ] ~mutations:[ int "b" ] ~subscriptions:[ subscription ] in
  check_answer schema "everything" roots
    (data
       {|{"__schema": {"queryType": {"name": "Query"}, "mutationType": {"name": "Mutation"},
                       "subscriptionType": {"name": "Subscription"}}}|});
  let names =
    [ "Query"; "Int"; "Mutation"; "Subscription"; "__Schema"; "String"; "__Type"; "__TypeKind";
      "Boolean"; "__Field"; "__InputValue"; "__EnumValue"; "__Directive"; "__DirectiveLocation" ]
  in
  check_answer schema "each type once" "{ __schema { types { name } } }"
    (data
       (Printf.sprintf {|{"__schema": {"types": [%s]}}|}
          (String.concat "," (List.map (Printf.sprintf {|{"name": "%s"}|}) names))));
  check_answer schema "directives"
    "{ __schema { directives {
         name isRepeatable locations args { name type { ofType { name } } } } } }"
    (data
       (Printf.sprintf {|{"__schema": {"directives": [%s]}}|}
          (String.concat ","
             (List.map
                (Printf.sprintf
                   {|{"name": "%s", "isRepeatable": false,
                      "locations": ["FIELD", "FRAGMENT_SPREAD", "INLINE_FRAGMENT"],
                      "args": [{"name": "if", "type": {"ofType": {"name": "Boolean"}}}]}|})
                [ "skip"; "include" ]))))

(* What tools send: getIntrospectionQuery of graphql-js 17 with all its options. *)
let question_of_tools =
  let rec of_type depth =
    if depth = 0 then "" else " ofType { name kind" ^ of_type (depth - 1) ^ " }"
  in
  {|query IntrospectionQuery {
      __schema {
        description
        queryType { name kind }
        mutationType { name kind }
        subscriptionType { name kind }
        types { ...FullType }
        directives(includeDeprecated: true) {
          name description isRepeatable isDeprecated deprecationReason locations
          args(includeDeprecated: true) { ...InputValue }
        }
      }
    }
    fragment FullType on __Type {
      kind name description specifiedByURL isOneOf
      fields(includeDeprecated: true) {
        name description
        args(includeDeprecated: true) { ...InputValue }
        type { ...TypeRef }
        isDeprecated deprecationReason
      }
      inputFields(includeDeprecated: true) { ...InputValue }
      interfaces { ...TypeRef }
      enumValues(includeDeprecated: true) { name description isDeprecated deprecationReason }
      possibleTypes { ...TypeRef }
    }
    fragment InputValue on __InputValue {
      name description type { ...TypeRef } defaultValue isDeprecated deprecationReason
    }
    fragment TypeRef on __Type { kind name|}
  ^ of_type 9 ^ " }"

let tools () =
  match execute schema question_of_tools ~operation_name:"IntrospectionQuery" with
  | `Assoc [ ("data", `Assoc [ ("__schema", `Assoc fields) ]) ] -> (
      match List.assoc_opt "types" fields with
      | Some (`List types) -> Alcotest.(check int) "types" 17 (List.length types)
      | _ -> Alcotest.fail "there are no types")
  | other -> Alcotest.failf "an error: %s" (to_text other)

(* A field leads to its type, and that to its fields. So the answer to a short question can
   be as large as one likes. *)
let depth () =
  let rec fields depth = if depth = 0 then "name" else inside depth "fields"
  and inside depth list = Printf.sprintf "%s { type { %s } }" list (fields (depth - 1)) in
  let ask selection = Printf.sprintf "{ __schema { types { %s } } }" selection in
  (match execute schema (ask (fields 2)) with
   | `Assoc [ ("data", _) ] -> ()
   | other -> Alcotest.failf "two lists: %s" (to_text other));
  let too_deep = invalid "There are more than 2 lists of fields or types inside each other" in
  let check name document = check name document too_deep in
  check "three lists" (ask (fields 3));
  check "of different kinds" (ask "possibleTypes { interfaces { fields { name } } }");
  check "in fragments"
    (ask "...a"
     ^ " fragment a on __Type { fields { type { ...b } } }"
     ^ " fragment b on __Type { inputFields { type { interfaces { name } } } }")

let () =
  Alcotest.run "GraphQL, introspection"
    [ ( "introspection",
        [ case "types" types;
          case "deprecated" deprecated;
          case "the whole schema" whole_schema;
          case "the question of tools" tools;
          case "depth" depth ] ) ]
