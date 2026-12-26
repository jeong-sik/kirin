(** Writing a schema as JSON Schema. *)

open Schema_type

type definition = { id : int; mutable keywords : (string * Yojson.Safe.t) list }

let rules_of rules = List.map (fun rule -> rule.keyword) rules
let typed name keywords = ("type", `String name) :: keywords
let strings names : Yojson.Safe.t = `List (List.map (fun name -> `String name) names)

let rec describe : type a. definition Names.t ref -> a t -> (string * Yojson.Safe.t) list =
 fun definitions schema ->
  match schema with
  | Text rules -> typed "string" (rules_of rules)
  | Int rules -> typed "integer" (rules_of rules)
  | Float rules -> typed "number" (rules_of rules)
  | Bool -> typed "boolean" []
  | Enum { allowed; by_name = _ } -> typed "string" [ ("enum", strings allowed) ]
  | Constant constant -> [ ("const", (constant :> Yojson.Safe.t)) ]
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
    (match Names.find_opt node.name !definitions with
     | Some definition when definition.id = id -> ()
     | Some _ ->
       invalid_arg (Printf.sprintf "Schema.json_schema: two recursive schemas have the name %S" node.name)
     | None ->
       let definition = { id; keywords = [] } in
       definitions := Names.add node.name definition !definitions;
       definition.keywords <- describe definitions (body_of node));
    [ ("$ref", `String ("#/$defs/" ^ node.name)) ]

(* The members of an object, in the order of the declaration. *)
and record : type a. definition Names.t ref -> a shape -> (string * Yojson.Safe.t) list =
 fun definitions shape ->
  let described schema = function
    | None -> describe definitions schema
    | Some text -> describe definitions schema @ [ ("description", `String text) ]
  in
  let rec fields : type a. a shape -> (string * (string * Yojson.Safe.t) list * bool) list = function
    | Return _ -> []
    | Field { name; schema; default; description } ->
      [ (name, described schema description, Option.is_none default) ]
    | Optional { name; schema; description } -> [ (name, described schema (if name = "" then description else None), false) ]
    | Both (one, other) ->
      let one = fields one in
      one @ fields other
    | Apply (_, shape) -> fields shape
  in
  let fields = fields shape in
  let properties = List.map (fun (name, keywords, _) -> (name, `Assoc keywords)) fields in
  let required = List.filter_map (fun (name, _, is_required) -> if is_required then Some name else None) fields in
  typed "object"
    (("properties", `Assoc properties)
     :: (if required = [] then [] else [ ("required", strings required) ]))

let json_schema schema : Yojson.Safe.t =
  let definitions = ref Names.empty in
  let keywords = describe definitions schema in
  let named (name, { keywords; id = _ }) = (name, `Assoc keywords) in
  match Names.bindings !definitions with
  | [] -> `Assoc keywords
  | definitions -> `Assoc (keywords @ [ ("$defs", `Assoc (List.map named definitions)) ])
