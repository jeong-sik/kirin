(* The values that a document can give to a field, and those that come back. *)

open Graphql_support

(* -- values -------------------------------------------------------------------------------- *)

type color = Red | Green

let colors = [ G.enum_value "RED" ~value:Red; G.enum_value "GREEN" ~value:Green ]

type day = { year : int; month : int; day : int }

let day =
  G.scalar "Day" ~coerce:(fun { year; month; day } ->
    `String (Printf.sprintf "%04d-%02d-%02d" year month day))

let day_argument =
  G.Arg.scalar "Day" ~coerce:(function
    | `String text ->
      Scanf.sscanf_opt text "%4d-%2d-%2d%!" (fun year month day -> { year; month; day })
      |> Option.to_result ~none:"there is no such day"
    | _ -> Error "a day is a text")

type filter = { tag : string option; except : filter option }

let filter =
  G.Arg.(
    fix (fun recursive ->
      recursive.obj "Filter"
        ~fields:(fun filter -> [ arg "tag" ~typ:string; arg "except" ~typ:filter ])
        ~coerce:(fun tag except -> { tag; except })))

let rec describe { tag; except } =
  Option.value tag ~default:"everything"
  ^ Option.fold except ~none:"" ~some:(fun filter -> " but not " ^ describe filter)

(* A field that gives back what it gets. *)
let echo name typ argument =
  G.field name ~typ
    ~args:G.Arg.[ arg "value" ~typ:argument ]
    ~resolve:(fun _ () value -> value)

let values =
  G.schema
    [ echo "int" G.int G.Arg.int;
      echo "float" G.float G.Arg.float;
      echo "text" G.string G.Arg.string;
      echo "flag" G.bool G.Arg.bool;
      echo "id" G.id G.Arg.id;
      echo "color" (G.enum "Color" ~values:colors) (G.Arg.enum "Color" ~values:colors);
      echo "numbers" (G.list G.int) (G.Arg.list G.Arg.int);
      echo "table" (G.list (G.list G.int)) (G.Arg.list (G.Arg.list G.Arg.int));
      echo "day" day day_argument;
      G.field "filter" ~typ:G.string
        ~args:G.Arg.[ arg "by" ~typ:filter ]
        ~resolve:(fun _ () by -> Option.map describe by);
      G.field "page" ~typ:(G.non_null G.int)
        ~args:G.Arg.[ arg' "first" ~typ:int ~default:(`Int 20) ]
        ~resolve:(fun _ () first -> first) ]

let arguments () =
  let check name document expected = check_answer values name document (data expected) in
  check "each type"
    {|{ int(value: 3) float(value: 1.5) text(value: "a\n\"가\"") flag(value: true) id(value: "x")
        color(value: GREEN) numbers(value: [1, 2]) table(value: [[1], [2, 3]])
        day(value: "2026-12-28") }|}
    {|{"int": 3, "float": 1.5, "text": "a\n\"가\"", "flag": true, "id": "x",
       "color": "GREEN", "numbers": [1, 2], "table": [[1], [2, 3]], "day": "2026-12-28"}|};
  let nothing = {|{"int": null, "color": null, "numbers": null, "day": null, "filter": null}|} in
  check "left out" "{ int color numbers day filter }" nothing;
  check "null"
    "{ int(value: null) color(value: null) numbers(value: null) day(value: null)
       filter(by: null) }"
    nothing;
  check "an integer where a Float or an ID is expected" "{ float(value: 3) id(value: 3) }"
    {|{"float": 3.0, "id": "3"}|};
  check "one value for a list" "{ numbers(value: 1) table(value: 1) }"
    {|{"numbers": [1], "table": [[1]]}|};
  check "one value for each list in a list" "{ table(value: [1, 2]) }" {|{"table": [[1], [2]]}|};
  check "null in a list" "{ numbers(value: [1, null]) }" {|{"numbers": [1, null]}|};
  check "a default" "{ page }" {|{"page": 20}|};
  check "another value" "{ page(first: 3) }" {|{"page": 3}|};
  check "an object" {|{ filter(by: {except: {tag: "b", except: {}}, tag: "a"}) }|}
    {|{"filter": "a but not b but not everything"}|};
  check "the largest and the smallest Int"
    "{ a: int(value: 2147483647) b: int(value: -2147483648) }"
    {|{"a": 2147483647, "b": -2147483648}|}

let variables_of_a_request () =
  let check name ?given document expected =
    check_answer values name ?given document (data expected)
  in
  let default = "query ($v: Int = 5) { int(value: $v) }" in
  check "a default" default {|{"int": 5}|};
  check "a value" default ~given:{|{"v": 6}|} {|{"int": 6}|};
  check "null is a value" default ~given:{|{"v": null}|} {|{"int": null}|};
  check "nothing is as if it was left out" "query ($n: Int) { page(first: $n) }" {|{"page": 20}|};
  check "in the place of a value that has to be there"
    "query ($n: Int = 7) { page(first: $n) }" {|{"page": 7}|};
  check "nothing in a list is null" "query ($n: Int) { numbers(value: [1, $n]) }"
    {|{"numbers": [1, null]}|};
  check "inside of an object" ~given:{|{"tag": "a", "not": {"tag": "b"}}|}
    "query ($tag: String, $not: Filter) { filter(by: {tag: $tag, except: $not}) }"
    {|{"filter": "a but not b"}|};
  check "nothing in an object is as if it was left out"
    "query ($tag: String) { filter(by: {tag: $tag}) }" {|{"filter": "everything"}|};
  check "what JSON has for each type"
    ~given:
      {|{"int": 1.0, "float": 2, "color": "RED", "id": 7, "numbers": 3, "day": "2026-01-02"}|}
    "query ($int: Int!, $float: Float, $color: Color, $id: ID, $numbers: [Int], $day: Day) {
       int(value: $int) float(value: $float) color(value: $color) id(value: $id)
       numbers(value: $numbers) day(value: $day) }"
    {|{"int": 1, "float": 2.0, "color": "RED", "id": "7", "numbers": [3], "day": "2026-01-02"}|};
  check "a number that OCaml has no int for" ~given:{|{"v": 99999999999999999999}|}
    "query ($v: ID, $f: Float = 1) { id(value: $v) float(value: $f) }"
    {|{"id": "99999999999999999999", "float": 1.0}|};
  check "one that the operation does not have" default ~given:{|{"other": {"a": [1]}}|}
    {|{"int": 5}|}

let directives () =
  let check name given expected =
    check_answer values name ~given
      "query ($x: Boolean!, $y: Boolean = true) {
         a: page @skip(if: $x) b: page @include(if: $x) c: page @skip(if: $x) @include(if: $y)
         ... @include(if: $x) { d: page } ...f @skip(if: $x) }
       fragment f on Query { e: page }"
      (data expected)
  in
  check "one way" {|{"x": true}|} {|{"b": 20, "d": 20}|};
  check "the other way" {|{"x": false}|} {|{"a": 20, "c": 20, "e": 20}|};
  check "one of two is enough" {|{"x": false, "y": false}|} {|{"a": 20, "e": 20}|}

let () =
  Alcotest.run "GraphQL, values"
    [ ( "values",
        [ case "arguments" arguments;
          case "variables" variables_of_a_request;
          case "directives" directives ] ) ]
