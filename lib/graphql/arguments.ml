type t = {
  shape : Shape.t;
  variables : Variables.t;
  values : Budget.t;
}

let max_values = 1_000_000
let invalid format = Refusal.refuse Invalid format

let make shape variables =
  let refusal =
    Printf.sprintf
      "The arguments have more than %d values, and a variable counts each time that it is used"
      max_values
  in
  { shape; variables; values = Budget.create max_values refusal }

(* What has to stand somewhere. Nobody knows that for the inside of a scalar of the
   application. *)
type place = { typ : Shape.typ; has_default : bool }

let place_of known name : place option =
  List.find_map
    (fun (argument : Shape.argument) ->
      if String.equal argument.name name then
        Some { typ = argument.typ; has_default = Option.is_some argument.default }
      else None)
    known

let item_of { typ; _ } =
  match typ with
  | ListType item | NonNullType (ListType item) -> Some { typ = item; has_default = false }
  | NamedType _ | NonNullType (NamedType _ | NonNullType _) -> None

(* A single value may stand for a list with only this one. *)
let fields_of t { typ; _ } =
  match Shape.find t.shape (Shape.name_of_typ typ) with
  | Some { kind = Input fields; _ } -> fields
  | Some { kind = Scalar | Enum _ | Object _ | Interface _ | Union _; _ } | None -> []

(* -- Variables: section 5.8.5 of the GraphQL specification --------------------------------- *)

let rec fits (variable : Shape.typ) (place : Shape.typ) =
  match variable, place with
  | NonNullType variable, NonNullType place -> fits variable place
  | NonNullType variable, (ListType _ | NamedType _) -> fits variable place
  | ListType variable, ListType place -> fits variable place
  | NamedType variable, NamedType place -> String.equal variable place
  | ListType _, (NonNullType _ | NamedType _) | NamedType _, (NonNullType _ | ListType _) ->
    false

let is_allowed (variable : Variables.variable) place =
  match variable.typ, place.typ with
  | (ListType _ | NamedType _), NonNullType typ when variable.has_default || place.has_default
    ->
    fits variable.typ typ
  | (NonNullType _ | ListType _ | NamedType _), _ -> fits variable.typ place.typ

let variable t place name =
  match Variables.find t.variables name with
  | None -> invalid "The variable $%s is not defined" name
  | Some variable ->
    Option.iter
      (fun place ->
        if not (is_allowed variable place) then
          invalid "The variable $%s is a %s, but %s is expected where it is used" name
            (Shape.typ_to_string variable.typ)
            (Shape.typ_to_string place.typ))
      place;
    Budget.spend t.values variable.size;
    variable.value

(* -- Values -------------------------------------------------------------------------------- *)

let check_names given =
  let add seen (name, _) =
    if Shape.Name_set.mem name seen then invalid "There are two values for %s" name;
    Shape.Name_set.add name seen
  in
  ignore (List.fold_left add Shape.Name_set.empty given : Shape.Name_set.t)

(* A variable without a value counts as not there: [None]. *)
let rec fill t ~depth place (value : Graphql_parser.value) : Input.value option =
  Budget.check_nesting Invalid depth;
  let count units = Budget.spend t.values units in
  match value with
  | `Variable name -> variable t place name
  | `List items ->
    count 1;
    let place = Option.bind place item_of in
    let fill_item item = Option.value (fill t ~depth:(depth + 1) place item) ~default:`Null in
    Some (`List (List.map fill_item items))
  | `Assoc fields ->
    count 1;
    let known = Option.fold place ~none:[] ~some:(fields_of t) in
    Some (`Assoc (fill_all t ~depth:(depth + 1) known fields))
  | `Float number ->
    Budget.check_number Invalid number;
    count 1;
    Some (`Float number)
  | (`String text | `Enum text) as value ->
    count (1 + Budget.blocks text);
    Some value
  | (`Null | `Int _ | `Bool _) as value ->
    count 1;
    Some value

and fill_all t ~depth known given =
  check_names given;
  List.filter_map
    (fun (name, value) ->
      Budget.spend t.values (Budget.blocks name);
      let value = fill t ~depth (place_of known name) value in
      Option.map (fun value -> (name, value)) value)
    given

let read t ~of_:owner known given reader =
  List.iter
    (fun (name, _) ->
      if Option.is_none (place_of known name) then invalid "%s has no argument %s" owner name)
    given;
  let values = fill_all t ~depth:0 known given in
  match Guard.run ("a type of the arguments of " ^ owner) (fun () -> reader values) with
  | Some (Ok result) -> (values, result)
  | Some (Error (problem : Input.problem)) ->
    invalid "The argument %s of %s %s" (Input.place "" problem.at) owner problem.what
  | None -> Refusal.broken ()
