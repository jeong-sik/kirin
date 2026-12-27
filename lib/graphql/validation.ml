type t = {
  shape : Shape.t;
  introspection : bool;
  arguments : Arguments.t;
  names : Budget.t;
}

(* An error of a field has the names of all fields around it, so long names in a deep
   operation could make a very long answer. Names of fewer than 64 bytes count nothing. *)
let max_names = 1_000_000

let names_are_too_long =
  "The names of the fields are too long: an error of a field has those of all fields around it"

(* [types { fields { type { fields { name }}}}}] has two. The number of types multiplies the
   answer for each of them. graphql-js has the same limit. *)
let max_lists_of_types = 2

let invalid format = Refusal.refuse Invalid format

let is_left_out t directives =
  let check (seen, left_out) ({ name; arguments } : Graphql_parser.directive) =
    let directive =
      match Directive.of_name name with
      | Some directive -> directive
      | None -> invalid "There is no directive @%s" name
    in
    if List.mem directive seen then invalid "The directive @%s is there twice" name;
    let _, leaves_out =
      Arguments.read t.arguments ~of_:("@" ^ name) Directive.arguments arguments
        (Directive.leaves_out directive)
    in
    (directive :: seen, left_out || leaves_out)
  in
  snd (List.fold_left check ([], false) directives)

let type_of_fragment t (parent : Shape.composite) name =
  match Shape.composite t.shape name with
  | None -> invalid "A fragment is on %s, which is no type with fields" name
  | Some inside ->
    if Shape.Name_set.disjoint parent.objects inside.objects then
      invalid "A fragment is on %s, and a %s is never that" name parent.name;
    inside

(* [names] and [lists] are about the fields around the selections: how long their names are,
   and how many of them are lists of types. *)
let rec select t ~names ~lists (parent : Shape.composite) selections =
  List.filter_map
    (fun (selection : Document.selection) ->
      match selection with
      | Fragment { on; directives; below } ->
        let inside = Option.fold on ~none:parent ~some:(type_of_fragment t parent) in
        let left_out = is_left_out t directives in
        let below = select t ~names ~lists inside below in
        if left_out then None else Some (Selection.On { objects = inside.objects; below })
      | Field field ->
        let left_out = is_left_out t field.directives in
        let field = select_field t ~names ~lists parent field in
        if left_out then None else Some (Selection.Field field))
    selections

and select_field t ~names ~lists (parent : Shape.composite)
    ({ key; name; arguments; below; _ } : Document.field) : Selection.field =
  let field =
    match Shape.Names.find_opt name parent.fields with
    | Some field -> field
    | None -> invalid "%s has no field %s" parent.name name
  in
  if Introspection.is_field name && not t.introspection then
    invalid "This server does not answer questions about its schema";
  let names = names + Budget.blocks key in
  Budget.spend t.names names;
  let is_list_of_types = Introspection.is_list_of_types ~parent:parent.name name in
  let lists = if is_list_of_types then lists + 1 else lists in
  if lists > max_lists_of_types then
    invalid "There are more than %d lists of fields or types inside each other"
      max_lists_of_types;
  let whole_name = parent.name ^ "." ^ name in
  let arguments, () =
    Arguments.read t.arguments ~of_:whole_name field.args arguments field.read
  in
  let below =
    match Shape.composite t.shape (Shape.name_of_typ field.typ), below with
    | Some inside, _ :: _ -> select t ~names ~lists inside below
    | None, [] -> []
    | Some inside, [] ->
      invalid "%s is a %s, so the document has to say which of its fields it wants" whole_name
        inside.name
    | None, _ :: _ ->
      invalid "%s is a %s, which has no fields" whole_name (Shape.typ_to_string field.typ)
  in
  { key; name; arguments; below }

(* Each answer to a subscription is one event of one field, and that is chosen before there
   are values for a directive. *)
let check_root_of_subscription selections =
  let no_directive : Graphql_parser.directive list -> unit = function
    | [] -> ()
    | { name; _ } :: _ -> invalid "@%s cannot stand at the field of a subscription" name
  in
  let rec fields selections =
    List.concat_map
      (fun (selection : Document.selection) ->
        match selection with
        | Field { key; name; directives; _ } ->
          no_directive directives;
          [ (key, name) ]
        | Fragment { directives; below; _ } ->
          no_directive directives;
          fields below)
      selections
  in
  match List.sort_uniq compare (fields selections) with
  | [ (_, name) ] when not (String.starts_with ~prefix:"__" name) -> ()
  | [ (_, name) ] -> invalid "A subscription cannot be only for %s" name
  | [] | _ :: _ :: _ -> invalid "A subscription has to be for one field"

let root_of shape (kind : Graphql_parser.optype) =
  let existing root what =
    match root with
    | Some root -> root
    | None -> invalid "This server has no %s" what
  in
  match kind with
  | Query -> Shape.query shape
  | Mutation -> existing (Shape.mutation shape) "mutations"
  | Subscription -> existing (Shape.subscription shape) "subscriptions"

let check shape ~introspection variables ({ kind; selections; _ } : Document.operation) =
  let root = root_of shape kind in
  (match kind with
   | Subscription -> check_root_of_subscription selections
   | Query | Mutation -> ());
  let t =
    { shape;
      introspection;
      arguments = Arguments.make shape variables;
      names = Budget.create max_names names_are_too_long }
  in
  let selected = select t ~names:0 ~lists:0 root selections in
  Overlap.check shape root selections;
  selected
