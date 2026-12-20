(** Relay Support for Kirin GraphQL
    
    This module provides helpers for building Relay-compliant GraphQL APIs,
    including Global Object Identification, Connections (Pagination), and Mutations.
*)

module Schema = Graphql.Schema

(** {1 Global Object Identification} *)

(** Convert a type name and ID to a global ID (base64 encoded) *)
let to_global_id type_name id =
  Base64.encode_string (type_name ^ ":" ^ id)

(** Decode a global ID into (type_name, id) tuple *)
let from_global_id global_id =
  match Base64.decode global_id with
  | Ok s ->
    (try
       let idx = String.index s ':' in
       Some (String.sub s 0 idx, String.sub s (idx + 1) (String.length s - idx - 1))
     with Not_found -> None)
  | Error _ -> None

(** {1 Pagination Types} *)

type page_info = {
  has_next_page : bool;
  has_previous_page : bool;
  start_cursor : string option;
  end_cursor : string option;
}

(** PageInfo GraphQL type *)
let page_info_type () =
  Schema.obj "PageInfo"
    ~fields:[
      Schema.field "hasNextPage"
        ~typ:(Schema.non_null Schema.bool)
        ~args:Schema.Arg.[]
        ~resolve:(fun _ p -> p.has_next_page);
      Schema.field "hasPreviousPage"
        ~typ:(Schema.non_null Schema.bool)
        ~args:Schema.Arg.[]
        ~resolve:(fun _ p -> p.has_previous_page);
      Schema.field "startCursor"
        ~typ:Schema.string
        ~args:Schema.Arg.[]
        ~resolve:(fun _ p -> p.start_cursor);
      Schema.field "endCursor"
        ~typ:Schema.string
        ~args:Schema.Arg.[]
        ~resolve:(fun _ p -> p.end_cursor);
    ]

type 'node edge = {
  cursor : string;
  node : 'node;
}

type 'node connection = {
  edges : 'node edge list;
  page_info : page_info;
  total_count : int option;
}

(** Create connection and edge types for a given node type *)
let connection_definitions name node_type =
  let edge_type =
    Schema.obj (name ^ "Edge")
      ~fields:[
        Schema.field "node"
          ~typ:(Schema.non_null node_type)
          ~args:Schema.Arg.[]
          ~resolve:(fun _ e -> e.node);
        Schema.field "cursor"
          ~typ:(Schema.non_null Schema.string)
          ~args:Schema.Arg.[]
          ~resolve:(fun _ e -> e.cursor);
      ]
  in
  let connection_type =
    Schema.obj (name ^ "Connection")
      ~fields:[
        Schema.field "edges"
          ~typ:(Schema.list (Schema.non_null edge_type))
          ~args:Schema.Arg.[]
          ~resolve:(fun _ c -> Some c.edges);
        Schema.field "pageInfo"
          ~typ:(Schema.non_null (page_info_type ()))
          ~args:Schema.Arg.[]
          ~resolve:(fun _ c -> c.page_info);
        Schema.field "totalCount"
          ~typ:Schema.int
          ~args:Schema.Arg.[]
          ~resolve:(fun _ c -> c.total_count);
      ]
  in
  (connection_type, edge_type)

(** {1 Pagination Helpers} *)

(** Standard Relay connection arguments *)
let args () = Schema.Arg.[
  arg "first" ~typ:int;
  arg "after" ~typ:string;
  arg "last" ~typ:int;
  arg "before" ~typ:string;
]

type connection_args = {
  first : int option;
  after : string option;
  last : int option;
  before : string option;
}

(** Extract connection arguments from resolve function args *)
let get_args first after last before =
  { first; after; last; before }

(** Default cap on [first] / [last] page size.

    A resolver that passes the client's [first]/[last] through unchanged
    lets the client choose the cost of the traversal: [first: 1_000_000]
    against {!connection_from_list} walks a million elements and encodes
    a million cursors.  Typical paginated lists ask for 50 or fewer, so
    1000 does not shorten a normal page. *)
let default_max_page_size = 1000

type connection_error =
  | Malformed_cursor of string
  | Cursor_out_of_range of int
  | Negative_first of int
  | Negative_last of int

let connection_error_message = function
  | Malformed_cursor _ -> "invalid cursor: not issued by this server"
  | Cursor_out_of_range _ -> "invalid cursor: out of range for this list"
  | Negative_first n -> Printf.sprintf "first must not be negative (got %d)" n
  | Negative_last n -> Printf.sprintf "last must not be negative (got %d)" n

let encode_cursor i = Base64.encode_string (string_of_int i)

(* A cursor this module issues is the base64 of [string_of_int i], where
   [i] is the index of an edge: [0 <= i < count].  [int_of_string_opt]
   also reads "0x1", "1_0" and "+1", so the decoded text must be the
   canonical form of the integer it parses to. *)
let decode_cursor ~count cursor =
  match Base64.decode cursor with
  | Error _ -> Error (Malformed_cursor cursor)
  | Ok decoded ->
    match int_of_string_opt decoded with
    | Some i when string_of_int i = decoded ->
      if i < 0 || i >= count then Error (Cursor_out_of_range i) else Ok i
    | Some _ | None -> Error (Malformed_cursor cursor)

(** Create a connection from a list (in-memory pagination).

    Implements the Relay Connection Specification pagination algorithm:
    {ol
      {- If [after] is set, remove edges before and including that cursor.}
      {- If [before] is set, remove edges after and including that cursor.}
      {- If [first] is set, keep only the first [first] edges from the slice.}
      {- If [last] is set, keep only the last [last] edges from the slice.}
    }

    For large datasets, use database-level pagination instead.
*)
let connection_from_list ?(max_page_size = default_max_page_size)
    ?(total_count) list args =
  if max_page_size < 1 then
    invalid_arg "Graphql_relay.connection_from_list: max_page_size must be positive";
  let ( let* ) = Result.bind in
  let count = List.length list in
  let total = Option.value total_count ~default:count in
  (* Reject a negative count (the Relay spec requires an error) and clamp
     a large one before it reaches the slice math. *)
  let page_size ~negative = function
    | None -> Ok None
    | Some n when n < 0 -> Error (negative n)
    | Some n -> Ok (Some (min n max_page_size))
  in
  let* first = page_size ~negative:(fun n -> Negative_first n) args.first in
  let* last = page_size ~negative:(fun n -> Negative_last n) args.last in

  (* Step 1-2: apply after/before to narrow the index range *)
  let* after_idx = match args.after with
    | Some cursor -> Result.map succ (decode_cursor ~count cursor)
    | None -> Ok 0
  in
  let* before_idx = match args.before with
    | Some cursor -> decode_cursor ~count cursor  (* exclusive: up to but not including *)
    | None -> Ok count
  in
  let range_start = after_idx in
  let range_end = min before_idx count in

  (* Step 3: apply first to the narrowed range *)
  let range_start, range_end =
    match first with
    | Some f when range_start + f < range_end -> (range_start, range_start + f)
    | _ -> (range_start, range_end)
  in
  (* Step 4: apply last to the narrowed range *)
  let range_start, range_end =
    match last with
    | Some l when range_end - l > range_start -> (range_end - l, range_end)
    | _ -> (range_start, range_end)
  in

  let sliced =
    list
    |> List.filteri (fun i _ -> i >= range_start && i < range_end)
  in

  let edges = List.mapi (fun i node ->
    { cursor = encode_cursor (range_start + i); node }
  ) sliced in

  (* Relay spec: hasPreviousPage is true when last is set and more edges
     exist before the returned slice within the after..before range.
     hasNextPage is true when first is set and more edges exist after
     the returned slice within the after..before range. *)
  let has_previous_page =
    match last with
    | Some _ -> range_start > after_idx
    | None -> range_start > 0
  in
  let has_next_page =
    match first with
    | Some _ -> range_end < (min before_idx count)
    | None -> range_end < count
  in

  let page_info = {
    has_next_page;
    has_previous_page;
    start_cursor = (match edges with [] -> None | e :: _ -> Some e.cursor);
    end_cursor = (match List.rev edges with [] -> None | e :: _ -> Some e.cursor);
  } in

  Ok { edges; page_info; total_count = Some total }

(** {1 Node Interface} *)

(** Create the Node interface and node field *)
let node_definitions () =
  let node_interface = Schema.interface "Node"
    ~fields:(fun _ -> [
      Schema.abstract_field "id"
        ~typ:(Schema.non_null Schema.guid)
        ~args:Schema.Arg.[]
    ])
  in
  
  let node_field resolve_fn = 
    Schema.field "node"
      ~typ:node_interface
      ~args:Schema.Arg.[
        arg "id" ~typ:(Schema.Arg.non_null Schema.Arg.guid)
      ]
      ~resolve:(fun ctx () id -> resolve_fn ctx id)
  in
  
  (node_interface, node_field)


(** {1 Mutation Helpers} *)

(*
(** Create a Relay-compliant mutation input type *)
let mutation_input name fields =
  Schema.Arg.obj name
    ~fields:(
      Schema.Arg.arg "clientMutationId" ~typ:Schema.Arg.string :: fields
    )
    ~coerce:(fun client_mutation_id rest -> (client_mutation_id, rest))

(** Create a Relay-compliant mutation payload type *)
let mutation_payload name fields =
  Schema.obj name
    ~fields:(fun _ ->
      Schema.field "clientMutationId"
        ~typ:Schema.string
        ~args:Schema.Arg.[]
        ~resolve:(fun _ (id, _) -> id) :: fields
    )
*)
