open Schema_type
open Schema_parts

type definition = {
  id : int;
  first_user : string option;
  mutable keywords : (string * Yojson.Safe.t) list;
}

type definitions = { place : string; user : string option; table : definition Names.t ref }

let definitions place = { place; user = None; table = ref Names.empty }
let used_by user definitions = { definitions with user = Some user }

let refuse_name name first_user user =
  let where =
    match first_user, user with
    | Some one, Some other when one <> other -> Printf.sprintf ", in %s and in %s" one other
    | Some one, _ | None, Some one -> ", in " ^ one
    | None, None -> ""
  in
  invalid_arg
    (Printf.sprintf
       "Schema: two schemas have the name %S%s. Give one of them another name, or make it once and use that value everywhere."
       name where)

let type_of : Schema_error.constant -> string = function
  | `String _ -> "string"
  | `Int _ -> "integer"
  | `Bool _ -> "boolean"

let rules_of rules = List.map (fun rule -> rule.keyword) rules
let typed name keywords = ("type", `String name) :: keywords
let strings names : Yojson.Safe.t = `List (List.map (fun name -> `String name) names)

let rec describe : type a. definitions -> a t -> (string * Yojson.Safe.t) list =
 fun definitions schema ->
  match schema with
  | Text rules -> typed "string" (rules_of rules)
  | Int rules -> typed "integer" (rules_of rules)
  | Float rules -> typed "number" (rules_of rules)
  | Bool -> typed "boolean" []
  | Enum { allowed; by_name = _ } -> typed "string" [ ("enum", strings allowed) ]
  | Constant constant -> typed (type_of constant) [ ("const", (constant :> Yojson.Safe.t)) ]
  | Raw -> []
  | File -> [ ("contentMediaType", `String "application/octet-stream") ]
  | List { counts; distinct; item } ->
    typed "array"
      (("items", `Assoc (describe definitions item))
       :: rules_of counts
       @ if distinct then [ ("uniqueItems", `Bool true) ] else [])
  | Nullable schema ->
    [ ("anyOf", `List [ `Assoc (describe definitions schema); `Assoc (typed "null" []) ]) ]
  | Record { fields; additional } ->
    record definitions fields.shape
    @ if additional then [] else [ ("additionalProperties", `Bool false) ]
  | Tagged { tag; cases = { allowed; by_name } } ->
    let case name =
      let { shape; names = _ } = Names.find name by_name in
      let with_tag = Both (Field { name = tag; schema = Constant (`String name); default = None; description = None }, shape) in
      `Assoc (record definitions with_tag)
    in
    [ ("oneOf", `List (List.map case allowed)) ]
  | Any_of { schemas; recursive = _ } ->
    [ ("anyOf", `List (List.map (fun schema -> `Assoc (describe definitions schema)) schemas)) ]
  | Map (_, schema) -> describe definitions schema
  | Recursive node ->
    let id = Type.Id.uid node.id in
    (match Names.find_opt node.name !(definitions.table) with
     | Some definition when definition.id = id -> ()
     | Some { first_user; _ } -> refuse_name node.name first_user definitions.user
     | None ->
       let definition = { id; first_user = definitions.user; keywords = [] } in
       definitions.table := Names.add node.name definition !(definitions.table);
       definition.keywords <- describe definitions (body_of node));
    [ ("$ref", `String (definitions.place ^ node.name)) ]

(* The members of an object, in the order of the declaration. *)
and record : type a. definitions -> a shape -> (string * Yojson.Safe.t) list =
 fun definitions shape ->
  let fields = fields_of shape in
  let property { name; schema = Any schema; description; is_required = _ } =
    let description = Option.map (fun text -> ("description", `String text)) description in
    (name, `Assoc (describe definitions schema @ Option.to_list description))
  in
  let required = List.filter_map (fun field -> if field.is_required then Some field.name else None) fields in
  typed "object"
    (("properties", `Assoc (List.map property fields))
     :: (if required = [] then [] else [ ("required", strings required) ]))

let defined definitions : (string * Yojson.Safe.t) list =
  List.map
    (fun (name, { keywords; id = _; first_user = _ }) -> (name, `Assoc keywords))
    (Names.bindings !(definitions.table))

let json_schema schema : Yojson.Safe.t =
  let definitions = definitions "#/$defs/" in
  let keywords = describe definitions schema in
  match defined definitions with
  | [] -> `Assoc keywords
  | defined -> `Assoc (keywords @ [ ("$defs", `Assoc defined) ])
