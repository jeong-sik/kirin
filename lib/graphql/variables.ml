module Names = Shape.Names

type variable = {
  typ : Shape.typ;
  has_default : bool;
  value : Input.value option;
  size : int;
}

type t = variable Names.t

let invalid format = Refusal.refuse Invalid format
let bad format = Refusal.refuse Bad_variables format

let read_as input value =
  match (input : Shape.input) with
  | Nullable typ -> Result.map ignore (Input.read typ value)
  | Required typ -> Result.map ignore (Input.read typ value)

let of_json input json =
  match (input : Shape.input) with
  | Nullable typ -> Input.of_json typ json
  | Required typ -> Input.of_json typ json

let check reason ~what name input value =
  match Guard.run ("the type of $" ^ name) (fun () -> read_as input value) with
  | Some (Ok ()) -> ()
  | Some (Error problem) ->
    Refusal.refuse reason "%s %s %s" what (Input.place ("$" ^ name) problem.at) problem.what
  | None -> Refusal.broken ()

let rec nesting depth : Shape.typ -> int = function
  | NamedType _ -> depth
  | ListType typ | NonNullType typ -> nesting (depth + 1) typ

let variable shape given ({ name; typ; default_value } : Graphql_parser.variable_definition) =
  Budget.check_nesting Invalid (nesting 0 typ);
  let input =
    match Shape.input shape typ with
    | Some input -> input
    | None ->
      invalid "The variable $%s has the type %s, which no argument has" name
        (Shape.typ_to_string typ)
  in
  let has_default =
    match default_value with
    | None | Some `Null -> false
    | Some _ -> true
  in
  let checked reason ~what value =
    let size = Budget.size reason (value : Input.value :> Graphql_parser.value) in
    check reason ~what name input value;
    { typ; has_default; value = Some value; size }
  in
  let default = Option.map (checked Refusal.Invalid ~what:"The default of") default_value in
  match Names.find_opt name given, default with
  | Some json, _ -> checked Bad_variables ~what:"The variable" (of_json input json)
  | None, Some default -> default
  | None, None ->
    (match input with
     | Required _ -> bad "The variable $%s is required" name
     | Nullable _ -> ());
    { typ; has_default; value = None; size = 0 }

let read shape definitions given =
  let given =
    List.fold_left
      (fun given (name, json) ->
        if Names.mem name given then bad "The variable $%s has two values" name;
        Names.add name json given)
      Names.empty given
  in
  List.fold_left
    (fun variables (definition : Graphql_parser.variable_definition) ->
      if Names.mem definition.name variables then
        invalid "Several variables are named $%s" definition.name;
      Names.add definition.name (variable shape given definition) variables)
    Names.empty definitions

let find variables name = Names.find_opt name variables
