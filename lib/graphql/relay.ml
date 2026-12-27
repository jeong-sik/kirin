(* The interface is in [kirin_graphql.mli]. *)

let value name typ get = Output.field name ~typ ~args:Input.[] ~resolve:(fun _ src -> get src)

(* -- Ids ----------------------------------------------------------------------------------- *)

let to_global_id type_name id = Base64.encode_string (type_name ^ ":" ^ id)

let from_global_id global_id =
  match Base64.decode global_id with
  | Error _ -> None
  | Ok text ->
    let split colon =
      (String.sub text 0 colon, String.sub text (colon + 1) (String.length text - colon - 1))
    in
    Option.map split (String.index_opt text ':')

let node_definitions () =
  let node =
    Output.(
      interface "Node" ~fields:(fun _ ->
        [ abstract_field "id" ~typ:(non_null id) ~args:Input.[] ]))
  in
  let node_field find =
    Output.field "node" ~typ:node
      ~args:Input.[ arg "id" ~typ:(non_null id) ]
      ~resolve:(fun info () id -> find info id)
  in
  (node, node_field)

(* -- Types for pages ----------------------------------------------------------------------- *)

type page_info = {
  has_next_page : bool;
  has_previous_page : bool;
  start_cursor : string option;
  end_cursor : string option;
}

type 'node edge = {
  cursor : string;
  node : 'node;
}

type 'node connection = {
  edges : 'node edge list;
  page_info : page_info;
  total_count : int option;
}

let page_info_type () =
  Output.(
    obj "PageInfo"
      ~fields:
        [ value "hasNextPage" (non_null bool) (fun page -> page.has_next_page);
          value "hasPreviousPage" (non_null bool) (fun page -> page.has_previous_page);
          value "startCursor" string (fun page -> page.start_cursor);
          value "endCursor" string (fun page -> page.end_cursor) ])

let connection_definitions name node_type =
  let open Output in
  let edge =
    obj (name ^ "Edge")
      ~fields:
        [ value "node" (non_null node_type) (fun edge -> edge.node);
          value "cursor" (non_null string) (fun edge -> edge.cursor) ]
  in
  let connection =
    obj (name ^ "Connection")
      ~fields:
        [ value "edges" (list (non_null edge)) (fun connection -> Some connection.edges);
          value "pageInfo" (non_null (page_info_type ())) (fun connection -> connection.page_info);
          value "totalCount" int (fun connection -> connection.total_count) ]
  in
  (connection, edge)

(* -- A page of a list ---------------------------------------------------------------------- *)

type connection_args = {
  first : int option;
  after : string option;
  last : int option;
  before : string option;
}

let args () =
  Input.
    [ arg "first" ~typ:int;
      arg "after" ~typ:string;
      arg "last" ~typ:int;
      arg "before" ~typ:string ]

let get_args first after last before = { first; after; last; before }

(* A resolver that passes [first] on would let the client choose how long it takes. Lists on a
   page have 50 objects or fewer. *)
let default_max_page_size = 1000

type connection_error =
  | Malformed_cursor of string
  | Cursor_out_of_range of int
  | Negative_first of int
  | Negative_last of int

let to_error error =
  let message =
    match error with
    | Malformed_cursor _ -> "invalid cursor: not issued by this server"
    | Cursor_out_of_range _ -> "invalid cursor: out of range for this list"
    | Negative_first n -> Printf.sprintf "first must not be negative (got %d)" n
    | Negative_last n -> Printf.sprintf "last must not be negative (got %d)" n
  in
  Error.make ~code:"BAD_USER_INPUT" message

let encode_cursor i = Base64.encode_string (string_of_int i)

(* A cursor is the base64 of [string_of_int i], where [i] is the index of an edge.
   [int_of_string_opt] also reads "0x1", "1_0" and "+1", so the text has to be the one that
   [string_of_int] writes. *)
let decode_cursor ~count cursor =
  match Base64.decode cursor with
  | Error _ -> Error (Malformed_cursor cursor)
  | Ok text -> (
      match int_of_string_opt text with
      | Some i when String.equal (string_of_int i) text ->
        if i < 0 || i >= count then Error (Cursor_out_of_range i) else Ok i
      | Some _ | None -> Error (Malformed_cursor cursor))

(* The algorithm of the Relay specification: [after] and [before] cut the list, then [first]
   takes edges from the beginning, and then [last] from the end. *)
let connection_from_list ?(max_page_size = default_max_page_size) ?total_count list args =
  if max_page_size < 1 then
    invalid_arg "Relay.connection_from_list: max_page_size must be positive";
  let ( let* ) = Result.bind in
  let count = List.length list in
  let page_size ~negative = function
    | None -> Ok None
    | Some n when n < 0 -> Error (negative n)
    | Some n -> Ok (Some (min n max_page_size))
  in
  let* first = page_size ~negative:(fun n -> Negative_first n) args.first in
  let* last = page_size ~negative:(fun n -> Negative_last n) args.last in
  let* after =
    match args.after with
    | Some cursor -> Result.map succ (decode_cursor ~count cursor)
    | None -> Ok 0
  in
  let* before =
    match args.before with
    | Some cursor -> decode_cursor ~count cursor
    | None -> Ok count
  in
  let end_ = Option.fold first ~none:before ~some:(fun first -> min before (after + first)) in
  let start = Option.fold last ~none:after ~some:(fun last -> max after (end_ - last)) in
  let edges =
    List.filteri (fun i _ -> i >= start && i < end_) list
    |> List.mapi (fun i node -> { cursor = encode_cursor (start + i); node })
  in
  let page_info =
    { (* Without [last] or [first] it is cheap to say what the whole list has. *)
      has_previous_page = (match last with Some _ -> start > after | None -> start > 0);
      has_next_page = (match first with Some _ -> end_ < before | None -> end_ < count);
      start_cursor = Option.map (fun edge -> edge.cursor) (List.nth_opt edges 0);
      end_cursor = Option.map (fun edge -> edge.cursor) (List.nth_opt (List.rev edges) 0) }
  in
  Ok { edges; page_info; total_count = Some (Option.value total_count ~default:count) }
