module Names = Map.Make (String)

let max_length = 1_000_000
let max_selections = 5_000
let max_nesting = 200
let max_value_nesting = 64
let max_steps = 20_000_000
let max_steps_below = 500_000

exception Refused of string

let refuse format = Printf.ksprintf (fun message -> raise (Refused message)) format

let choose ?operation_name document =
  let operations =
    List.filter_map
      (function Graphql_parser.Operation operation -> Some operation | Fragment _ -> None)
      document
  in
  match operation_name with
  | None -> (
      match operations with
      | [ operation ] -> operation
      | [] -> refuse "The document has no operation"
      | _ :: _ :: _ -> refuse "The document has several operations, so operationName has to say which")
  | Some name -> (
      match
        List.filter (fun (o : Graphql_parser.operation) -> o.name = Some name) operations
      with
      | [ operation ] -> operation
      | [] -> refuse "There is no operation \"%s\"" name
      | _ :: _ :: _ -> refuse "Several operations are named \"%s\"" name)

let fragments_of document =
  List.fold_left
    (fun fragments -> function
      | Graphql_parser.Operation _ -> fragments
      | Fragment ({ name; _ } as fragment) ->
        if Names.mem name fragments then refuse "Several fragments are named \"%s\"" name;
        Names.add name fragment fragments)
    Names.empty document

(* An inline fragment in place of each spread. What is left of the limits is known on the
   way down, so a document that is too large does not get far. *)
let write_out (fragments : Graphql_parser.fragment Names.t) selections =
  let left = ref max_selections in
  let rec write ~depth ~inside selections =
    List.map
      (fun (selection : Graphql_parser.selection) : Graphql_parser.selection ->
        if !left = 0 then
          refuse "The operation has more than %d fields and fragments, with its fragments written out"
            max_selections;
        (match selection with
         | InlineFragment _ | FragmentSpread _ when depth > max_nesting ->
           refuse "The operation has more than %d fields and fragments inside each other" max_nesting
         | Field _ | InlineFragment _ | FragmentSpread _ -> ());
        (match selection with Field _ -> decr left | InlineFragment _ | FragmentSpread _ -> ());
        let write = write ~depth:(depth + 1) in
        match selection with
        | Field field ->
          let selection_set = write ~inside field.selection_set in
          if depth > max_nesting then
            refuse "The operation has more than %d fields and fragments inside each other" max_nesting;
          Field { field with selection_set }
        | InlineFragment fragment ->
          InlineFragment { fragment with selection_set = write ~inside fragment.selection_set }
        | FragmentSpread { name; directives } -> (
            if Names.mem name inside then refuse "The fragment \"%s\" contains itself" name;
            match Names.find_opt name fragments with
            | None -> refuse "There is no fragment \"%s\"" name
            | Some { type_condition; selection_set; _ } ->
              let selection_set = write ~inside:(Names.add name () inside) selection_set in
              InlineFragment { type_condition = Some type_condition; directives; selection_set }))
      selections
  in
  write ~depth:1 ~inside:Names.empty selections

(* -- How long the library is busy ---------------------------------------------------

   A step is what it takes to compare two names. *)

(* To copy a value, or to print it in an error. *)
let steps_for_a_value = 10

(* What is long counts as several, one for each block of so many bytes. *)
let block = 64
let blocks text = String.length text / block

(* The library copies and prints what is inside of a list or an object again for each one
   around it. [variables] has the sizes of the values that variables stand for. *)
let rec value_size variables ~depth : Graphql_parser.value -> int = function
  | _ when depth > max_value_nesting + 1 ->
    refuse "A value is nested deeper than %d levels" max_value_nesting
  | `Null | `Int _ | `Float _ | `Bool _ -> depth + 1
  | `String text | `Enum text -> (depth + 1) * (1 + blocks text)
  | `Variable name ->
    let size = Option.fold (Names.find_opt name variables) ~none:1 ~some:(fun _ -> 1) in
    (depth + 1) * (blocks name + size)
  | `List values ->
    List.fold_left
      (fun size value -> size + value_size variables ~depth:(depth + 1) value)
      (depth + 1) values
  | `Assoc fields -> depth + 1 + fields_size variables ~depth:(depth + 1) fields

and fields_size variables ~depth fields =
  List.fold_left
    (fun size (name, value) ->
      size + ((depth + 1) * blocks name) + value_size variables ~depth value)
    0 fields

let directives_size variables directives =
  List.fold_left
    (fun size ({ name; arguments } : Graphql_parser.directive) ->
      size + 1 + blocks name + fields_size variables ~depth:0 arguments)
    0 directives

(* Those of the request take the place of the defaults, as in the library. *)
let sizes_of_variables (operation : Graphql_parser.operation) variables =
  let add sizes (name, value) =
    let value = (value : Graphql_parser.const_value :> Graphql_parser.value) in
    (* With [min] no sum of them is too large for an [int]. *)
    Names.add name (lazy (min max_steps (value_size Names.empty ~depth:0 value))) sizes
  in
  let default ({ name; default_value; _ } : Graphql_parser.variable_definition) =
    Option.map (fun value -> (name, value)) default_value
  in
  List.fold_left add Names.empty
    (List.filter_map default operation.variable_definitions @ variables)

(* What is selected for one object: how many fields, how many blocks their names have, and
   the selections below each name. *)
type fields = {
  count : int;
  length : int;
  below : Graphql_parser.selection list list Names.t;
}

(* The library merges fields with the same name by comparing each name with all others. It
   does so at the end of every inline fragment, and once more with what is around the
   fragment. Then it goes on with all that is selected below one name. *)
let check_steps variables selections =
  let budget limit =
    let left = ref limit in
    fun steps ->
      if steps > !left then
        refuse
          "The operation is too much work: it has too many fields next to each other or in nested \
           fragments, or too large arguments";
      left := !left - steps
  in
  (* What is below a field may be there for each object of a list. *)
  let once = budget max_steps and for_each_object = budget max_steps_below in
  (* The error of a field has the names of all fields around it. *)
  let longer path name = path + 1 + blocks name in
  let rec go_through spend ~path sets =
    let look_at size = spend (steps_for_a_value * size) in
    let merge { count; length; _ } =
      (* Two names are equal or not after the blocks of the shorter one, and that is at most
         half of the blocks of both. *)
      spend ((count - 1) * length / 2)
    in
    let rec add fields : Graphql_parser.selection -> fields = function
      | Field { alias; name; arguments; directives; selection_set } ->
        let response_name = Option.value alias ~default:name in
        look_at
          (longer path response_name + blocks name
           + fields_size variables ~depth:0 arguments
           + directives_size variables directives);
        let add_set sets = Some (selection_set :: List.filteri (fun i _ -> i < 9) (Option.value sets ~default:[])) in
        { count = fields.count + 1;
          length = longer fields.length response_name;
          below = Names.update response_name add_set fields.below }
      | InlineFragment { directives; selection_set; _ } ->
        look_at (directives_size variables directives);
        let inside = all { count = 0; length = 0; below = fields.below } selection_set in
        { count = fields.count + inside.count;
          length = fields.length + inside.length;
          below = inside.below }
      (* [write_out] has left none. *)
      | FragmentSpread _ -> fields
    and all fields = List.fold_left add fields in
    let fields = List.fold_left all { count = 0; length = 0; below = Names.empty } sets in
    merge fields;
    let longer path _ = path + 1 in
    Names.iter (fun name -> go_through (budget max_steps_below) ~path:(longer path name)) fields.below
  in
  go_through once ~path:0 [ selections ]

let parse text =
  if String.length text > max_length then
    Error (Printf.sprintf "The document has more than %d bytes" max_length)
  else
    match Graphql_parser.parse text with
    | Ok _ as document -> document
    | Error message -> Error ("Parse error: " ^ message)
    (* Its lexer reads numbers with [int_of_string], and has no rule for a text that does not
       end or has an unknown escape sequence. *)
    | exception Not_found -> Error "Parse error: a number or a text in it cannot be read"

let read ?operation_name ~variables text =
  match parse text with
  | Error _ as error -> error
  | Ok document -> (
      match
        let operation = choose ?operation_name document in
        let selection_set = write_out (fragments_of document) operation.selection_set in
        check_steps (sizes_of_variables operation variables) selection_set;
        { operation with selection_set }
      with
      | operation -> Ok operation
      | exception Refused message -> Error message)

let asks_about_schema (operation : Graphql_parser.operation) =
  let rec asks selections =
    List.exists
      (function
        | Graphql_parser.Field { name; _ } -> name = "__schema" || name = "__type"
        | InlineFragment { selection_set; _ } -> asks selection_set
        (* {!read} has written them out. *)
        | FragmentSpread _ -> false)
      selections
  in
  asks operation.selection_set
