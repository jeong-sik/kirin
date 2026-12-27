(* The samples of docs/API.md and of kirin_graphql.mli that are about types, as in
   [test_graphql_docs]. *)

open Graphql_support

(* -- "A Schema", "Arguments" ---------------------------------------------------------------- *)

module Date = struct
  type t = Day of string

  let of_iso8601 text = if String.length text = 10 then Some (Day text) else None
  let to_iso8601 (Day text) = text
end

type color = Red | Green
type post = { id : string; author : string; tag : string; color : color }
type period = { from : Date.t; until : Date.t option }
type point = { x : float; y : float }
type filter = { tag : string option; not : filter option }

module Posts = struct
  let find posts ~tag ~author ~first =
    let has_tag (post : post) = Option.fold tag ~none:true ~some:(String.equal post.tag) in
    List.filter (fun (post : post) -> post.author = author && has_tag post) posts
    |> List.filteri (fun i _ -> i < first)

  let with_id posts id = List.find_opt (fun (post : post) -> post.id = id) posts
end

module Written = struct
  open Kirin_graphql

  let color =
    enum "Color" ~values:[ enum_value "RED" ~value:Red; enum_value "GREEN" ~value:Green ]

  let date = scalar "Date" ~coerce:(fun day -> `String (Date.to_iso8601 day))

  let post =
    obj "Post"
      ~fields:[ field "color" ~typ:color ~args:Arg.[] ~resolve:(fun _ post -> Some post.color) ]
end

module Arguments_sample = struct
  open Kirin_graphql

  let post = Written.post

  let posts =
    field "posts"
      ~typ:(non_null (list (non_null post)))
      ~args:
        Arg.[
          arg "tag" ~typ:string;                    (* tag: String         string option *)
          arg "author" ~typ:(non_null id);          (* author: ID!         string *)
          arg' "first" ~typ:int ~default:(`Int 20)  (* first: Int! = 20    int *)
        ]
      ~resolve:(fun info () tag author first -> Posts.find info.ctx ~tag ~author ~first)

  let one_post =
    io_field "post" ~typ:post
      ~args:Arg.[ arg "id" ~typ:(non_null id) ]
      ~resolve:(fun info () id ->
        match Posts.with_id info.ctx id with
        | Some _ as post -> Ok post
        | None -> Error (error ~code:"NOT_FOUND" "There is no such post"))

  let date =
    Arg.scalar "Date" ~coerce:(function
      | `String text -> Option.to_result (Date.of_iso8601 text) ~none:"there is no such day"
      | _ -> Error "a date is a text, such as \"2026-12-24\"")

  let period =
    Arg.(obj "Period"
      ~fields:[ arg "from" ~typ:(non_null date); arg "until" ~typ:date ]
      ~coerce:(fun from until -> { from; until }))

  let point =
    Arg.(obj "PointInput"
      ~fields:[ arg "x" ~typ:(non_null float); arg "y" ~typ:(non_null float) ]
      ~coerce:(fun x y -> { x; y }))

  let filter =
    Arg.(fix (fun recursive ->
      recursive.obj "Filter"
        ~fields:(fun filter -> [ arg "tag" ~typ:string; arg "not" ~typ:filter ])
        ~coerce:(fun tag not -> { tag; not })))

  let rec tags { tag; not } = Option.to_list tag @ Option.fold not ~none:[] ~some:tags

  let schema =
    schema
      [ posts;
        one_post;
        field "last" ~typ:Written.date
          ~args:Arg.[ arg "in" ~typ:(non_null period) ]
          ~resolve:(fun _ () { from; until } -> Some (Option.value until ~default:from));
        field "far" ~typ:(non_null float)
          ~args:Arg.[ arg "from" ~typ:(non_null point) ]
          ~resolve:(fun _ () { x; y } -> Float.hypot x y);
        field "tags"
          ~typ:(non_null (list (non_null string)))
          ~args:Arg.[ arg "of" ~typ:(non_null filter) ]
          ~resolve:(fun _ () filter -> tags filter) ]
end

let arguments () =
  let answer =
    Kirin_graphql.execute Arguments_sample.schema
      ~ctx:
        [ { id = "7"; author = "1"; tag = "sea"; color = Green };
          { id = "8"; author = "1"; tag = "hill"; color = Red };
          { id = "9"; author = "2"; tag = "sea"; color = Red } ]
  in
  check_json "a list of arguments"
    (data
       {|{"all": [{"color": "GREEN"}, {"color": "RED"}], "sea": [{"color": "GREEN"}],
          "one": [{"color": "GREEN"}]}|})
    (answer
       {|{ all: posts(author: 1) { color } sea: posts(author: 1, tag: "sea") { color }
           one: posts(author: 1, first: 1) { color } }|});
  check_json "with an error"
    (partial
       [ error "There is no such post" ~path:{|["no"]|} ~code:"NOT_FOUND" ]
       {|{"yes": {"color": "RED"}, "no": null}|})
    (answer "{ yes: post(id: 8) { color } no: post(id: 10) { color } }");
  check_json "a type of its own" (data {|{"last": "2026-12-24"}|})
    (answer {|{ last(in: {from: "2026-12-24"}) }|});
  check_json "a text that is none"
    (invalid "The argument in.from of Query.last is not a valid Date: there is no such day")
    (answer {|{ last(in: {from: "Monday"}) }|});
  check_json "objects" (data {|{"far": 5.0, "tags": ["a", "b"]}|})
    (answer {|{ far(from: {x: 3, y: 4}) tags(of: {tag: "a", not: {tag: "b"}}) }|})

(* -- "Objects That Lead to Others" --------------------------------------------------------- *)

module Recursive_sample = struct
  open Kirin_graphql

  type author = Author
  type text = Text of author

  let posts_of _ author = Some [ Text author ]
  let author_of _ (Text author) = author

  let user, post =
    fix (fun recursive ->
      ( recursive.obj "User" ~fields:(fun (_, post) ->
          [ field "posts" ~typ:(list (non_null post)) ~args:Arg.[] ~resolve:posts_of ]),
        recursive.obj "Post" ~fields:(fun (user, _) ->
          [ field "author" ~typ:(non_null user) ~args:Arg.[] ~resolve:author_of ]) ))

  let named name =
    obj name
      ~fields:
        [ field "name" ~typ:(non_null string) ~args:Arg.[] ~resolve:(fun _ name -> name) ]

  let cat = named "Cat"
  let dog = named "Dog"
  let tom = "Tom"
  let rex = "Rex"

  let pet : (_, [ `Pet ]) abstract_typ =
    interface "Pet" ~fields:(fun _ ->
      [ abstract_field "name" ~typ:(non_null string) ~args:Arg.[] ])

  let cat_as_pet = add_type pet cat
  let dog_as_pet = add_type pet dog

  let pets =
    field "pets"
      ~typ:(non_null (list (non_null pet)))
      ~args:Arg.[]
      ~resolve:(fun _ () -> [ cat_as_pet tom; dog_as_pet rex ])

  let schema =
    schema
      [ field "user" ~typ:user ~args:Arg.[] ~resolve:(fun _ () -> Some Author);
        field "post" ~typ:post ~args:Arg.[] ~resolve:(fun _ () -> Some (Text Author));
        pets ]
end

let recursive () =
  let check = check_answer Recursive_sample.schema in
  check "two that lead to each other" "{ user { posts { author { __typename } } } }"
    (data {|{"user": {"posts": [{"author": {"__typename": "User"}}]}}|});
  check "one of several" "{ pets { __typename name } }"
    (data
       {|{"pets": [{"__typename": "Cat", "name": "Tom"}, {"__typename": "Dog", "name": "Rex"}]}|})

let () =
  Alcotest.run "GraphQL, samples of types"
    [ ( "samples",
        [ case "arguments" arguments; case "objects that lead to others" recursive ] ) ]
