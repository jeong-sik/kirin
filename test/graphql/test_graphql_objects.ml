(* Which fields of which objects come back, and in which order everything happens. *)

open Graphql_support

type user = { id : int; name : string }
type post = { title : string; by : int }

let users = [ { id = 1; name = "Ann" }; { id = 2; name = "Bob" } ]
let posts = [ { title = "One"; by = 1 }; { title = "Two"; by = 2 }; { title = "Three"; by = 1 } ]
let find id = List.find_opt (fun user -> user.id = id) users

let user, post =
  G.fix (fun recursive ->
    ( recursive.obj "User" ~fields:(fun (_, post) ->
        [ G.field "id" ~typ:(G.non_null G.int) ~args:G.Arg.[] ~resolve:(fun _ user -> user.id);
          G.field "name" ~typ:(G.non_null G.string) ~args:G.Arg.[]
            ~resolve:(fun _ user -> user.name);
          G.field "posts"
            ~typ:(G.non_null (G.list (G.non_null post)))
            ~args:G.Arg.[]
            ~resolve:(fun _ user -> List.filter (fun post -> post.by = user.id) posts) ]),
      recursive.obj "Post" ~fields:(fun (user, _) ->
        [ G.field "title" ~typ:(G.non_null G.string) ~args:G.Arg.[]
            ~resolve:(fun _ post -> post.title);
          G.field "author" ~typ:user ~args:G.Arg.[] ~resolve:(fun _ post -> find post.by) ]) ))

let blog =
  G.schema
    [ G.field "user" ~typ:user
        ~args:G.Arg.[ arg "id" ~typ:(non_null int) ]
        ~resolve:(fun _ () id -> find id);
      G.field "posts" ~typ:(G.non_null (G.list (G.non_null post))) ~args:G.Arg.[]
        ~resolve:(fun _ () -> posts) ]

let objects () =
  let check name document expected = check_answer blog name document (data expected) in
  check "objects that lead to each other" "{ user(id: 1) { name posts { title author { id } } } }"
    {|{"user": {"name": "Ann", "posts": [{"title": "One", "author": {"id": 1}},
                                         {"title": "Three", "author": {"id": 1}}]}}|};
  check "nobody" "{ user(id: 3) { name } }" {|{"user": null}|};
  check "in the order of the document, under other names"
    "{ b: user(id: 2) { is: name id } a: user(id: 1) { id } }"
    {|{"b": {"is": "Bob", "id": 2}, "a": {"id": 1}}|};
  check "the names of the types" "{ __typename user(id: 1) { type: __typename } }"
    {|{"__typename": "Query", "user": {"type": "User"}}|};
  check "one field, with all that is asked below it"
    "{ user(id: 1) { name posts { title } }
       posts { title }
       user(id: 1) { id posts { author { id } } } }"
    {|{"user": {"name": "Ann", "posts": [{"title": "One", "author": {"id": 1}},
                                         {"title": "Three", "author": {"id": 1}}], "id": 1},
       "posts": [{"title": "One"}, {"title": "Two"}, {"title": "Three"}]}|};
  check "fragments"
    "{ user(id: 1) { ...f id ... { is: name } ... on User { name } } }
     fragment f on User { ...g } fragment g on User { name }"
    {|{"user": {"name": "Ann", "id": 1, "is": "Ann"}}|}

let which_operation () =
  let document = "query a { user(id: 1) { id } } query b { user(id: 2) { id } }" in
  check_answer blog "the one with this name" document ~operation_name:"b"
    (data {|{"user": {"id": 2}}|})

(* What a resolver can know about the fields below its own. *)
let wants () =
  let seen = ref [] in
  let schema =
    G.schema
      [ G.field "user" ~typ:user ~args:G.Arg.[] ~resolve:(fun info () ->
          seen :=
            List.map info.wants
              [ []; [ "name" ]; [ "id" ]; [ "posts"; "title" ]; [ "posts"; "author"; "id" ];
                [ "posts"; "author"; "name" ] ];
          find 1) ]
  in
  let check name document expected =
    ignore (execute schema document : Yojson.Safe.t);
    Alcotest.(check (list bool)) name expected !seen
  in
  check "some of them" "{ user { name posts { ... { author { id } } } } }"
    [ true; true; false; false; true; false ];
  check "not what a directive leaves out"
    "{ user { is: name posts @skip(if: true) { title } posts { ...f } } }
     fragment f on Post { title }"
    [ true; true; false; true; false; false ]

(* -- one of several objects ---------------------------------------------------------------- *)

type cat = { name : string; lives : int }
type dog = { name : string; friend : cat }

let pet : (_, [ `Pet ]) G.abstract_typ =
  G.interface "Pet" ~fields:(fun pet ->
    [ G.abstract_field "name" ~typ:(G.non_null G.string) ~args:G.Arg.[];
      G.abstract_field "friend" ~typ:pet ~args:G.Arg.[] ])

let anything : (_, [ `Anything ]) G.abstract_typ = G.union "Anything"

let cat =
  G.obj "Cat"
    ~fields:
      [ G.field "name" ~typ:(G.non_null G.string) ~args:G.Arg.[]
          ~resolve:(fun _ (cat : cat) -> cat.name);
        G.field "friend" ~typ:pet ~args:G.Arg.[] ~resolve:(fun _ _ -> None);
        G.field "lives" ~typ:(G.non_null G.int) ~args:G.Arg.[] ~resolve:(fun _ cat -> cat.lives) ]

(* The friend of a dog is always a cat, and always there: that is a promise of its own. *)
let dog =
  G.obj "Dog"
    ~fields:
      [ G.field "name" ~typ:(G.non_null G.string) ~args:G.Arg.[]
          ~resolve:(fun _ (dog : dog) -> dog.name);
        G.field "friend" ~typ:(G.non_null cat) ~args:G.Arg.[] ~resolve:(fun _ dog -> dog.friend) ]

let cat_as_pet = G.add_type pet cat
let dog_as_pet = G.add_type pet dog
let cat_as_anything = G.add_type anything cat
let user_as_anything = G.add_type anything user

let one_of_several () =
  let tom = { name = "Tom"; lives = 7 } in
  let rex = { name = "Rex"; friend = tom } in
  let schema =
    G.schema
      [ G.field "pets" ~typ:(G.list pet) ~args:G.Arg.[]
          ~resolve:(fun _ () -> Some [ Some (cat_as_pet tom); None; Some (dog_as_pet rex) ]);
        G.field "search" ~typ:(G.list (G.non_null anything)) ~args:G.Arg.[]
          ~resolve:(fun _ () -> Some [ cat_as_anything tom; user_as_anything (List.hd users) ]) ]
  in
  let check name document expected = check_answer schema name document (data expected) in
  check "what they have in common" "{ pets { __typename name } }"
    {|{"pets": [{"__typename": "Cat", "name": "Tom"}, null,
               {"__typename": "Dog", "name": "Rex"}]}|};
  check "what only one of them has"
    "{ pets { ... on Cat { lives } ... on Dog { friend { lives } } } }"
    {|{"pets": [{"lives": 7}, null, {"friend": {"lives": 7}}]}|};
  check "both" "{ pets { friend { name } ... on Dog { friend { lives } } } }"
    {|{"pets": [{"friend": null}, null, {"friend": {"name": "Tom", "lives": 7}}]}|};
  check "a union" "{ search { __typename ... on User { id } ... on Pet { name } } }"
    {|{"search": [{"__typename": "Cat", "name": "Tom"}, {"__typename": "User", "id": 1}]}|}

(* -- mutations ----------------------------------------------------------------------------- *)

let mutations () =
  let log = ref [] in
  let say word =
    log := word :: !log;
    List.length !log
  in
  let schema =
    G.schema
      [ G.field "one" ~typ:G.int ~args:G.Arg.[] ~resolve:(fun _ () -> Some 1) ]
      ~mutations:
        [ G.field "say" ~typ:(G.non_null G.int)
            ~args:G.Arg.[ arg "word" ~typ:(non_null string) ]
            ~resolve:(fun _ () word -> say word);
          G.io_field "fail" ~typ:G.int ~args:G.Arg.[]
            ~resolve:(fun _ () -> Error (G.error "no"));
          G.io_field "stop" ~typ:(G.non_null G.int) ~args:G.Arg.[]
            ~resolve:(fun _ () -> Error (G.error "no")) ]
  in
  let check name document said expected =
    log := [];
    check_answer schema name document expected;
    Alcotest.(check (list string)) (name ^ ", what was done") said (List.rev !log)
  in
  check "one after the other" {|mutation { b: say(word: "b") a: say(word: "a") }|} [ "b"; "a" ]
    (data {|{"b": 1, "a": 2}|});
  check "a field that can be null does not stop the others"
    {|mutation { a: say(word: "a") fail b: say(word: "b") }|} [ "a"; "b" ]
    (partial [ error "no" ~path:{|["fail"]|} ] {|{"a": 1, "fail": null, "b": 2}|});
  (* The client sees nothing of the answer then, also not what comes later. *)
  check "one that cannot be null does" {|mutation { a: say(word: "a") stop b: say(word: "b") }|}
    [ "a" ]
    (partial [ error "no" ~path:{|["stop"]|} ] "null")

let () =
  Alcotest.run "GraphQL, objects"
    [ ( "objects",
        [ case "fields" objects;
          case "which operation" which_operation;
          case "what is wanted" wants;
          case "one of several" one_of_several ] );
      ("mutations", [ case "in their order" mutations ]) ]
