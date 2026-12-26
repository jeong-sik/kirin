module Names = Map.Make (String)

let max_length = 1_000_000
let max_selections = 5_000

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

(* What is known about a fragment while the operation is written out. *)
type progress =
  | Begun
  | Done of int * Graphql_parser.selection list

(* Each fragment is written out once, and everything that uses it shares the result.
   The numbers are those without sharing, because that is how often something is
   resolved. *)
let write_out (fragments : Graphql_parser.fragment Names.t) selections =
  let add n m =
    (* At once: a sum that goes on could exceed what an [int] holds. *)
    if n + m > max_selections then
      refuse "The operation selects more than %d fields, with its fragments written out"
        max_selections;
    n + m
  in
  let known = Hashtbl.create 16 in
  let rec all selections =
    List.fold_left_map
      (fun sum selection ->
        let size, selection = one selection in
        (add sum size, selection))
      0 selections
  and one : Graphql_parser.selection -> int * Graphql_parser.selection = function
    | Field field ->
      let size, selection_set = all field.selection_set in
      (add size 1, Field { field with selection_set })
    | InlineFragment fragment ->
      let size, selection_set = all fragment.selection_set in
      (add size 1, InlineFragment { fragment with selection_set })
    | FragmentSpread { name; directives } -> (
        match Names.find_opt name fragments with
        | None -> refuse "There is no fragment \"%s\"" name
        | Some { type_condition; selection_set; _ } ->
          let size, selection_set = fragment name selection_set in
          ( add size 1,
            InlineFragment { type_condition = Some type_condition; directives; selection_set } ))
  and fragment name selections =
    match Hashtbl.find_opt known name with
    | Some (Done (size, selections)) -> (size, selections)
    | Some Begun -> refuse "The fragment \"%s\" contains itself" name
    | None ->
      Hashtbl.replace known name Begun;
      let size, selections = all selections in
      Hashtbl.replace known name (Done (size, selections));
      (size, selections)
  in
  snd (all selections)

let parse text =
  if String.length text > max_length then
    Error (Printf.sprintf "The document has more than %d bytes" max_length)
  else Result.map_error (fun message -> "Parse error: " ^ message) (Graphql_parser.parse text)

let read ?operation_name text =
  match parse text with
  | Error _ as error -> error
  | Ok document -> (
      match
        let operation = choose ?operation_name document in
        { operation with
          selection_set = write_out (fragments_of document) operation.selection_set }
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
