(* Types that do not make a schema. The program finds out when it starts, and not when the
   first client asks. *)

open Graphql_support

let int name = G.field name ~typ:G.int ~args:G.Arg.[] ~resolve:(fun _ _ -> None)
let text name = G.field name ~typ:(G.non_null G.string) ~args:G.Arg.[] ~resolve:(fun _ _ -> "")
let of_type name typ = G.field name ~typ ~args:G.Arg.[] ~resolve:(fun _ () -> None)

let taking name typ =
  G.field name ~typ:G.int
    ~args:G.Arg.[ arg "value" ~typ ]
    ~resolve:(fun _ () _ -> None)

let refused cases () =
  List.iter
    (fun (why, fields) ->
      Alcotest.check_raises why
        (Invalid_argument ("Kirin_graphql.schema: " ^ why))
        (fun () -> ignore (G.schema (fields ()) : unit G.schema)))
    cases

let names =
  refused
    [ ("Query has no fields", fun () -> []);
      ("User has no fields", fun () -> [ of_type "user" (G.obj "User" ~fields:[]) ]);
      ("Query has x twice", fun () -> [ int "x"; int "y"; text "x" ]);
      ( {|Query has the name "first-name", which GraphQL does not allow|},
        fun () -> [ int "first-name" ] );
      ({|Query has the name "1st", which GraphQL does not allow|}, fun () -> [ int "1st" ]);
      ({|Query has the name "", which GraphQL does not allow|}, fun () -> [ int "" ]);
      ( "Query has the name __x, but two underscores are for the introspection",
        fun () -> [ int "__x" ] );
      ( {|a type has the name "My User", which GraphQL does not allow|},
        fun () -> [ of_type "user" (G.obj "My User" ~fields:[ int "x" ]) ] );
      ( "Query.x has value twice",
        fun () ->
          [ G.field "x" ~typ:G.int
              ~args:G.Arg.[ arg "value" ~typ:int; arg "value" ~typ:string ]
              ~resolve:(fun _ () _ _ -> None) ] ) ]

let color names =
  G.enum "Color" ~values:(List.map (fun name -> G.enum_value name ~value:name) names)

let types =
  refused
    [ ( "two different types are named User: type { a: Int }, and type { b(value: Int): Int }",
        fun () ->
          [ of_type "x" (G.obj "User" ~fields:[ int "a" ]);
            of_type "y" (G.obj "User" ~fields:[ taking "b" G.Arg.int ]) ] );
      ( "two different types are named Color: enum { RED }, and enum { RED; BLUE }",
        fun () ->
          let values = [ G.enum_value "RED" ~value:1; G.enum_value "BLUE" ~value:2 ] in
          [ of_type "x" (color [ "RED" ]); taking "y" (G.Arg.enum "Color" ~values) ] );
      ("Color has no values", fun () -> [ of_type "x" (color []) ]);
      ("Color has RED twice", fun () -> [ of_type "x" (color [ "RED"; "BLUE"; "RED" ]) ]);
      ("Color cannot have the value null", fun () -> [ of_type "x" (color [ "null" ]) ]);
      ("Found has no objects", fun () -> [ of_type "x" (G.union "Found") ]);
      ( "Found has Cat twice",
        fun () ->
          let cat = G.obj "Cat" ~fields:[ int "x" ] and found = G.union "Found" in
          let _cat_as_found = G.add_type found cat in
          let _cat_as_found = G.add_type found cat in
          [ of_type "x" found ] ) ]

let defaults =
  refused
    [ ( "Query.x has a default that does not fit: first is not a valid Int: found a text",
        fun () ->
          [ G.field "x" ~typ:G.int
              ~args:G.Arg.[ arg' "first" ~typ:int ~default:(`String "1") ]
              ~resolve:(fun _ () _ -> None) ] );
      ( "Size has a default that does not fit: width must not be null",
        fun () ->
          let size =
            G.Arg.(obj "Size" ~fields:[ arg' "width" ~typ:int ~default:`Null ] ~coerce:Fun.id)
          in
          [ taking "x" size ] ) ]

(* [promise] is the field of the interface Pet, and [fields] are those of Cat. *)
let pet promise fields () =
  let pet = G.interface "Pet" ~fields:(fun _ -> [ promise ]) in
  let _cat_as_pet = G.add_type pet (G.obj "Cat" ~fields) in
  [ of_type "pet" pet ]

let promise typ = G.abstract_field "name" ~typ ~args:G.Arg.[]

let interfaces =
  let named args = G.field "name" ~typ:G.string ~args ~resolve:(fun _ () _ -> None) in
  refused
    [ ( "Cat has no field name, but its interface Pet promises it",
        pet (promise G.string) [ int "x" ] );
      ( "Cat.name is a Int, but the interface Pet promises a String!",
        pet (promise (G.non_null G.string)) [ int "name" ] );
      ( "Cat.name is a String, but the interface Pet promises a String!",
        pet (promise (G.non_null G.string)) [ named G.Arg.[ arg "in" ~typ:string ] ] );
      ( "Cat.name has no argument in of the type String, but the interface Pet promises one",
        pet
          (G.abstract_field "name" ~typ:G.string ~args:G.Arg.[ arg "in" ~typ:string ])
          [ named G.Arg.[ arg "in" ~typ:int ] ] );
      ( "Cat.name requires the argument in, which the interface Pet does not know",
        pet (promise G.string) [ named G.Arg.[ arg "in" ~typ:(non_null string) ] ] ) ]

(* What fits, although it is not the same. *)
let accepted () =
  let check name fields =
    match G.schema (fields ()) with
    | (_ : unit G.schema) -> ()
    | exception Invalid_argument why -> Alcotest.failf "%s: %s" name why
  in
  check "a field that is never null" (pet (promise G.string) [ text "name" ]);
  check "an argument that may be left out"
    (pet (promise G.string)
       [ G.field "name" ~typ:G.string
           ~args:G.Arg.[ arg' "in" ~typ:string ~default:(`String "en") ]
           ~resolve:(fun _ () _ -> None) ]);
  check "one name for two types that are the same" (fun () ->
    [ of_type "x" (G.obj "User" ~fields:[ int "a" ]);
      of_type "y" (G.obj "User" ~fields:[ int "a" ]) ])

(* -- one type alone ------------------------------------------------------------------------ *)

let raises name message fn =
  Alcotest.check_raises name (Invalid_argument ("Kirin_graphql." ^ message)) (fun () ->
    ignore (Sys.opaque_identity (fn ())))

let never_null_twice () =
  let maybe = G.scalar "Maybe" ~coerce:(fun (_ : int option) -> `Null) in
  raises "a type" "non_null: this type is never null already" (fun () ->
    G.non_null (G.non_null maybe));
  let maybe = G.Arg.scalar "Maybe" ~coerce:(fun _ -> Ok (None : int option)) in
  raises "of an argument" "Arg.non_null: this type is never null already" (fun () ->
    G.Arg.(non_null (non_null maybe)))

let too_late () =
  let cat = G.obj "Cat" ~fields:[ int "x" ] and dog = G.obj "Dog" ~fields:[ int "x" ] in
  let pet : (_, [ `Pet ]) G.abstract_typ = G.union "Pet" in
  let _cat_as_pet = G.add_type pet cat in
  raises "no object" "add_type: it takes a union or an interface, and an object" (fun () ->
    G.add_type pet G.string "");
  ignore (G.schema [ of_type "pet" pet ] : unit G.schema);
  raises "after the schema" "add_type: Pet is in a schema already, so Dog comes too late"
    (fun () -> G.add_type pet dog ())

let () =
  Alcotest.run "GraphQL, schemas"
    [ ( "refused",
        [ case "names" names; case "types" types; case "defaults" defaults;
          case "interfaces" interfaces ] );
      ("accepted", [ case "what fits" accepted ]);
      ("types", [ case "never null twice" never_null_twice; case "add_type" too_late ]) ]
