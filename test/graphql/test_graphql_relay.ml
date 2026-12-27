(* What the client Relay expects from a server. *)

open Graphql_support
module Relay = G.Relay

let base64 = Base64.encode_string

(* -- ids ----------------------------------------------------------------------------------- *)

let ids () =
  let check name expected text =
    Alcotest.(check (option (pair string string))) name expected (Relay.from_global_id text)
  in
  Alcotest.(check string) "an id" (base64 "User:123") (Relay.to_global_id "User" "123");
  List.iter
    (fun (type_name, id) ->
      check (type_name ^ " " ^ id) (Some (type_name, id)) (Relay.to_global_id type_name id))
    [ ("User", "123"); ("User", "a:b"); ("User", ""); ("글", "하나") ];
  check "no base64" None "***";
  check "no type in it" None (base64 "User")

(* -- a page -------------------------------------------------------------------------------- *)

let letters = [ "a"; "b"; "c"; "d"; "e" ]

(* Cursors are the base64 of an index. *)
let at index = base64 (string_of_int index)

let page ?max_page_size ?total_count ?first ?after ?last ?before list =
  let args = Relay.get_args first after last before in
  match Relay.connection_from_list ?max_page_size ?total_count list args with
  | Ok page -> page
  | Error _ -> Alcotest.fail "these arguments are fine"

(* The letters of a page, with [<] and [>] when there are more on this side. *)
let describe ({ edges; page_info; _ } : string Relay.connection) =
  let nodes = List.map (fun (edge : string Relay.edge) -> edge.node) edges in
  (if page_info.has_previous_page then "<" else "")
  ^ String.concat "" nodes
  ^ if page_info.has_next_page then ">" else ""

let pages () =
  let check name expected page = Alcotest.(check string) name expected (describe page) in
  check "all" "abcde" (page letters);
  check "first" "ab>" (page letters ~first:2);
  check "first, after" "<cd>" (page letters ~first:2 ~after:(at 1));
  check "after" "<cde" (page letters ~after:(at 1));
  check "after the last one" "<" (page letters ~after:(at 4));
  check "last" "<de" (page letters ~last:2);
  check "last, before" "<bc>" (page letters ~last:2 ~before:(at 3));
  check "before" "abc>" (page letters ~before:(at 3));
  check "after and before" "<cd>" (page letters ~after:(at 1) ~before:(at 4));
  check "first and last" "<bc>" (page letters ~first:3 ~last:2);
  check "more than there are" "abcde" (page letters ~last:10);
  check "nothing wanted" ">" (page letters ~first:0);
  check "nothing there" "" (page [] ~last:2)

let page_by_page () =
  let rec forwards after =
    let page = page letters ~first:2 ?after in
    describe page
    :: (if page.page_info.has_next_page then forwards page.page_info.end_cursor else [])
  in
  let rec backwards before =
    let page = page letters ~last:2 ?before in
    describe page
    :: (if page.page_info.has_previous_page then backwards page.page_info.start_cursor else [])
  in
  let check = Alcotest.(check (list string)) in
  check "forwards" [ "ab>"; "<cd>"; "<e" ] (forwards None);
  check "backwards" [ "<de"; "<bc>"; "a>" ] (backwards None)

let cursors () =
  let { Relay.edges; page_info; total_count } = page letters ~first:2 ~after:(at 1) in
  Alcotest.(check (list string)) "of the edges" [ at 2; at 3 ]
    (List.map (fun (edge : string Relay.edge) -> edge.cursor) edges);
  Alcotest.(check (option string)) "the first one" (Some (at 2)) page_info.start_cursor;
  Alcotest.(check (option string)) "the last one" (Some (at 3)) page_info.end_cursor;
  Alcotest.(check (option int)) "of the whole list" (Some 5) total_count;
  let empty = page [] in
  Alcotest.(check (option string)) "of nothing" None empty.page_info.start_cursor;
  Alcotest.(check (option int)) "when it is known" (Some 500)
    (page letters ~total_count:500).total_count

(* -- what a client may ask for ------------------------------------------------------------- *)

let largest_page () =
  let size (page : _ Relay.connection) = List.length page.edges in
  let check name expected page = Alcotest.(check int) name expected (size page) in
  let long = List.init 1_500 Fun.id in
  check "first" 1_000 (page long ~first:1_000_000);
  check "last" 1_000 (page long ~last:max_int);
  check "of the application, first" 2 (page letters ~max_page_size:2 ~first:100);
  check "of the application, last" 2 (page letters ~max_page_size:2 ~last:100);
  Alcotest.check_raises "nothing fits"
    (Invalid_argument "Relay.connection_from_list: max_page_size must be positive") (fun () ->
      ignore (page letters ~max_page_size:0 : string Relay.connection))

let pp_error ppf : Relay.connection_error -> unit = function
  | Malformed_cursor cursor -> Format.fprintf ppf "Malformed_cursor %S" cursor
  | Cursor_out_of_range index -> Format.fprintf ppf "Cursor_out_of_range %d" index
  | Negative_first n -> Format.fprintf ppf "Negative_first %d" n
  | Negative_last n -> Format.fprintf ppf "Negative_last %d" n

let wrong_arguments () =
  let check name expected ?first ?after ?last ?before () =
    match Relay.connection_from_list letters (Relay.get_args first after last before) with
    | Ok page -> Alcotest.failf "%s: %s" name (describe page)
    | Error error -> Alcotest.(check (testable pp_error ( = ))) name expected error
  in
  (* [int_of_string] reads each of them as 1. *)
  List.iter
    (fun cursor -> check cursor (Malformed_cursor cursor) ~after:cursor ())
    [ base64 "0x1"; base64 "+1"; base64 "01"; base64 "1_" ];
  check "no base64" (Malformed_cursor "***") ~after:"***" ();
  check "no number" (Malformed_cursor (base64 "x")) ~before:(base64 "x") ();
  check "behind the last one" (Cursor_out_of_range 5) ~before:(at 5) ();
  check "before the first one" (Cursor_out_of_range (-1)) ~after:(at (-1)) ();
  check "first" (Negative_first (-1)) ~first:(-1) ();
  check "last" (Negative_last (-2)) ~last:(-2) ()

(* -- in a schema --------------------------------------------------------------------------- *)

(* Users and letters both have ids and pages. *)
let schema =
  let node, node_field = Relay.node_definitions () in
  let object_with name =
    G.obj name
      ~fields:
        [ G.field "id" ~typ:(G.non_null G.id) ~args:G.Arg.[]
            ~resolve:(fun _ id -> Relay.to_global_id name id) ]
  in
  let user = object_with "User" and letter = object_with "Letter" in
  let user_as_node = G.add_type node user and letter_as_node = G.add_type node letter in
  let find _ id =
    match Relay.from_global_id id with
    | Some ("User", "ann") -> Some (user_as_node "ann")
    | Some ("Letter", letter) when List.mem letter letters -> Some (letter_as_node letter)
    | Some _ | None -> None
  in
  let pages name typ list =
    let connection, _ = Relay.connection_definitions name typ in
    G.io_field (String.lowercase_ascii name ^ "s") ~typ:connection ~args:(Relay.args ())
      ~resolve:(fun _ () first after last before ->
        Relay.connection_from_list list (Relay.get_args first after last before)
        |> Result.map Option.some
        |> Result.map_error Relay.to_error)
  in
  G.schema [ node_field find; pages "User" user [ "ann" ]; pages "Letter" letter letters ]

let nodes () =
  let ask id = Printf.sprintf {|{ node(id: "%s") { __typename id } }|} id in
  let check name id expected = check_answer schema name (ask id) (data expected) in
  let found name id =
    check name id (Printf.sprintf {|{"node": {"__typename": "%s", "id": "%s"}}|} name id)
  in
  found "User" (Relay.to_global_id "User" "ann");
  found "Letter" (Relay.to_global_id "Letter" "c");
  check "nobody" (Relay.to_global_id "User" "bob") {|{"node": null}|};
  check "no id" "***" {|{"node": null}|}

let connections () =
  check_answer schema "two kinds of pages"
    {|{ letters(first: 1, after: "MQ==") {
          edges { cursor node { id } }
          pageInfo { hasNextPage hasPreviousPage startCursor endCursor }
          totalCount }
        users { totalCount } }|}
    (data
       (Printf.sprintf
          {|{"letters": {
               "edges": [{"cursor": "Mg==", "node": {"id": "%s"}}],
               "pageInfo": {"hasNextPage": true, "hasPreviousPage": true,
                            "startCursor": "Mg==", "endCursor": "Mg=="},
               "totalCount": 5},
             "users": {"totalCount": 1}}|}
          (Relay.to_global_id "Letter" "c")));
  let path = {|["letters"]|} and code = "BAD_USER_INPUT" in
  let check arguments message =
    check_answer schema arguments
      (Printf.sprintf "{ letters(%s) { totalCount } }" arguments)
      (partial [ error message ~path ~code ] {|{"letters": null}|})
  in
  check {|after: "a secret"|} "invalid cursor: not issued by this server";
  check {|after: "OTk="|} "invalid cursor: out of range for this list";
  check "first: -1" "first must not be negative (got -1)";
  check "last: -2" "last must not be negative (got -2)"

let () =
  Alcotest.run "GraphQL for Relay"
    [ ("ids", [ case "there and back" ids; case "nodes" nodes ]);
      ( "pages",
        [ case "every way to ask" pages; case "page by page" page_by_page;
          case "cursors" cursors; case "the largest page" largest_page;
          case "wrong arguments" wrong_arguments; case "in a schema" connections ] ) ]
