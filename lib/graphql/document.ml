module Names = Map.Make (String)

type selection =
  | Field of field
  | Fragment of fragment

and field = {
  key : string;
  name : string;
  arguments : (string * Graphql_parser.value) list;
  directives : Graphql_parser.directive list;
  below : selection list;
}

and fragment = {
  on : string option;
  directives : Graphql_parser.directive list;
  below : selection list;
}

type operation = {
  kind : Graphql_parser.optype;
  variables : Graphql_parser.variable_definition list;
  selections : selection list;
}

let unreadable format = Refusal.refuse Unreadable format
let no_operation format = Refusal.refuse No_operation format
let invalid format = Refusal.refuse Invalid format

(* For a character that it does not know, the lexer has the first byte in its message. *)
let printable text = if String.is_valid_utf_8 text then text else String.escaped text

let parse (limits : Limits.t) text =
  if String.length text > limits.bytes then
    unreadable "The document has more than %d bytes" limits.bytes;
  if not (String.is_valid_utf_8 text) then unreadable "The document is not valid UTF-8";
  match Graphql_parser.parse text with
  | Ok document -> document
  | Error message -> unreadable "%s" (printable message)
  (* The lexer reads numbers with [int_of_string], and has no rule for a text that does not
     end or has an escape sequence that it does not know. *)
  | exception Failure _ -> unreadable "A number or a text in the document cannot be read"

let choose operation_name document =
  let operations =
    List.filter_map
      (fun (definition : Graphql_parser.definition) ->
        match definition with
        | Operation operation -> Some operation
        | Fragment _ -> None)
      document
  in
  match operation_name with
  | None -> (
      match operations with
      | [ operation ] -> operation
      | [] -> no_operation "The document has no operation"
      | _ :: _ :: _ ->
        no_operation "The document has several operations, so operationName has to say which")
  | Some name -> (
      let has_name (operation : Graphql_parser.operation) = operation.name = Some name in
      match List.filter has_name operations with
      | [ operation ] -> operation
      | [] -> no_operation "The document has no operation of this name"
      | _ :: _ :: _ -> no_operation "Several operations are named %s" name)

let fragments_of document =
  List.fold_left
    (fun fragments (definition : Graphql_parser.definition) ->
      match definition with
      | Operation _ -> fragments
      | Fragment fragment ->
        if Names.mem fragment.name fragments then
          invalid "Several fragments are named %s" fragment.name;
        Names.add fragment.name fragment fragments)
    Names.empty document

let check_directives where : Graphql_parser.directive list -> unit = function
  | [] -> ()
  | { name; _ } :: _ -> invalid "The directive @%s cannot stand at %s" name where

(* What is left of the limits is known on the way down, so a document that is too large does
   not get far. *)
let write_out (limits : Limits.t) (fragments : Graphql_parser.fragment Names.t) selections =
  let left = ref limits.fields in
  let rec write ~depth ~inside selections =
    List.map
      (fun (selection : Graphql_parser.selection) ->
        if !left <= 0 then
          invalid
            "The operation has more than %d fields and fragments, with its fragments written out"
            limits.fields;
        if depth > limits.nesting then
          invalid "The operation has more than %d fields and fragments inside each other"
            limits.nesting;
        decr left;
        let write = write ~depth:(depth + 1) in
        match selection with
        | Field { alias; name; arguments; directives; selection_set } ->
          Field
            { key = Option.value alias ~default:name;
              name;
              arguments;
              directives;
              below = write ~inside selection_set }
        | InlineFragment { type_condition; directives; selection_set } ->
          Fragment { on = type_condition; directives; below = write ~inside selection_set }
        | FragmentSpread { name; directives } -> (
            if List.mem name inside then invalid "The fragment %s contains itself" name;
            match Names.find_opt name fragments with
            | None -> invalid "There is no fragment %s" name
            | Some fragment ->
              check_directives ("the fragment " ^ name) fragment.directives;
              let below = write ~inside:(name :: inside) fragment.selection_set in
              Fragment { on = Some fragment.type_condition; directives; below }))
      selections
  in
  write ~depth:1 ~inside:[] selections

let read limits ?operation_name text =
  Refusal.catch (fun () ->
    let document = parse limits text in
    let operation = choose operation_name document in
    check_directives "an operation" operation.directives;
    { kind = operation.optype;
      variables = operation.variable_definitions;
      selections = write_out limits (fragments_of document) operation.selection_set })
