let schema_field = "__schema"
let type_field = "__type"
let is_field name = List.mem name [ schema_field; type_field ]
let type_name = "__Type"

(* As in the rule MaxIntrospectionDepthRule of graphql-js. *)
let is_list_of_types ~parent field =
  String.equal parent type_name
  && List.mem field [ "fields"; "interfaces"; "possibleTypes"; "inputFields" ]

type kind =
  | SCALAR
  | OBJECT
  | INTERFACE
  | UNION
  | ENUM
  | INPUT_OBJECT
  | LIST
  | NON_NULL

let kinds =
  [ ("SCALAR", SCALAR);
    ("OBJECT", OBJECT);
    ("INTERFACE", INTERFACE);
    ("UNION", UNION);
    ("ENUM", ENUM);
    ("INPUT_OBJECT", INPUT_OBJECT);
    ("LIST", LIST);
    ("NON_NULL", NON_NULL) ]

let locations =
  [ "QUERY"; "MUTATION"; "SUBSCRIPTION"; "FIELD"; "FRAGMENT_DEFINITION"; "FRAGMENT_SPREAD";
    "INLINE_FRAGMENT"; "VARIABLE_DEFINITION"; "SCHEMA"; "SCALAR"; "OBJECT"; "FIELD_DEFINITION";
    "ARGUMENT_DEFINITION"; "INTERFACE"; "UNION"; "ENUM"; "ENUM_VALUE"; "INPUT_OBJECT";
    "INPUT_FIELD_DEFINITION"; "DIRECTIVE_DEFINITION" ]

(* Those of {!Directive.t}. *)
let locations_of_directives = [ "FIELD"; "FRAGMENT_SPREAD"; "INLINE_FRAGMENT" ]

let enum_of name values =
  Output.enum name
    ~values:(List.map (fun (name, value) -> Input.enum_value name ~value) values)

(* An argument of the fields whose items can be deprecated. *)
let including_deprecated () =
  Input.[ arg' "includeDeprecated" ~typ:bool ~default:(`Bool false) ]

let without_deprecated including deprecated items =
  if including then items else List.filter (fun item -> Option.is_none (deprecated item)) items

let some_named name = Shape.NamedType name

let fields described =
  let open Output in
  (* What a type leads to is in the schema too. *)
  let named name = Option.get (Shape.find (Lazy.force described) name) in
  (* What only a type with a name has: not a list, for example. *)
  let of_named get = function
    | Shape.NamedType name -> get (named name)
    | ListType _ | NonNullType _ -> None
  in
  let value name typ get = field name ~typ ~args:Input.[] ~resolve:(fun _ src -> get src) in
  let some_text name get = value name (non_null string) get in
  let text name get = value name string get in
  let deprecation reason =
    [ value "isDeprecated" (non_null bool) (fun src -> Option.is_some (reason src));
      text "deprecationReason" reason ]
  in
  let kind_of = function
    | Shape.NonNullType _ -> NON_NULL
    | ListType _ -> LIST
    | NamedType name -> (
        match (named name : Shape.named).kind with
        | Scalar -> SCALAR
        | Enum _ -> ENUM
        | Input _ -> INPUT_OBJECT
        | Object _ -> OBJECT
        | Interface _ -> INTERFACE
        | Union _ -> UNION)
  in
  let fields_of (typ : Shape.named) =
    match typ.kind with
    | Object { fields; _ } | Interface { fields; _ } -> Some fields
    | Scalar | Enum _ | Input _ | Union _ -> None
  in
  let interfaces_of (typ : Shape.named) =
    match typ.kind with
    | Object { interfaces; _ } -> Some (List.map some_named interfaces)
    | Interface _ -> Some []
    | Scalar | Enum _ | Input _ | Union _ -> None
  in
  let objects_of (typ : Shape.named) =
    match typ.kind with
    | Interface { objects; _ } | Union { objects } -> Some (List.map some_named objects)
    | Scalar | Enum _ | Input _ | Object _ -> None
  in
  let values_of (typ : Shape.named) =
    match typ.kind with
    | Enum values -> Some values
    | Scalar | Input _ | Object _ | Interface _ | Union _ -> None
  in
  let inputs_of (typ : Shape.named) =
    match typ.kind with
    | Input fields -> Some fields
    | Scalar | Enum _ | Object _ | Interface _ | Union _ -> None
  in
  let inside = function
    | Shape.ListType typ | NonNullType typ -> Some typ
    | NamedType _ -> None
  in
  let kind = enum_of "__TypeKind" kinds in
  let enum_value =
    obj "__EnumValue"
      ~fields:
        (some_text "name" (fun (value : Shape.value) -> value.name)
         :: text "description" (fun (value : Shape.value) -> value.doc)
         :: deprecation (fun (value : Shape.value) -> value.deprecated))
  in
  let typ, _, argument =
    fix (fun recursive ->
      ( recursive.obj type_name ~fields:(fun (typ, field_, argument) ->
          [ value "kind" (non_null kind) kind_of;
            text "name" (of_named (fun typ -> Some typ.name));
            text "description" (of_named (fun typ -> typ.doc));
            text "specifiedByURL" (fun _ -> None);
            field "fields" ~typ:(list (non_null field_)) ~args:(including_deprecated ())
              ~resolve:(fun _ src including ->
                Option.map
                  (without_deprecated including (fun (field : Shape.field) -> field.deprecated))
                  (of_named fields_of src));
            value "interfaces" (list (non_null typ)) (of_named interfaces_of);
            value "possibleTypes" (list (non_null typ)) (of_named objects_of);
            field "enumValues" ~typ:(list (non_null enum_value)) ~args:(including_deprecated ())
              ~resolve:(fun _ src including ->
                Option.map
                  (without_deprecated including (fun (value : Shape.value) -> value.deprecated))
                  (of_named values_of src));
            field "inputFields" ~typ:(list (non_null argument)) ~args:(including_deprecated ())
              ~resolve:(fun _ src _ -> of_named inputs_of src);
            value "ofType" typ inside;
            value "isOneOf" bool (fun src ->
              Option.map (fun _ -> false) (of_named inputs_of src)) ]),
        recursive.obj "__Field" ~fields:(fun (typ, _, argument) ->
          [ some_text "name" (fun (field : Shape.field) -> field.name);
            text "description" (fun (field : Shape.field) -> field.doc);
            field "args" ~typ:(non_null (list (non_null argument)))
              ~args:(including_deprecated ())
              ~resolve:(fun _ (field : Shape.field) _ -> field.args);
            value "type" (non_null typ) (fun (field : Shape.field) -> field.typ) ]
          @ deprecation (fun (field : Shape.field) -> field.deprecated)),
        recursive.obj "__InputValue" ~fields:(fun (typ, _, _) ->
          [ some_text "name" (fun (argument : Shape.argument) -> argument.name);
            text "description" (fun (argument : Shape.argument) -> argument.doc);
            value "type" (non_null typ) (fun (argument : Shape.argument) -> argument.typ);
            text "defaultValue" (fun (argument : Shape.argument) ->
              Option.map Input.to_string argument.default) ]
          @ deprecation (fun _ -> None)) ))
  in
  let location =
    enum_of "__DirectiveLocation" (List.map (fun location -> (location, location)) locations)
  in
  let directive =
    obj "__Directive"
      ~fields:
        ([ some_text "name" Directive.name;
           text "description" (fun directive -> Some (Directive.doc directive));
           value "isRepeatable" (non_null bool) (fun _ -> false);
           value "locations"
             (non_null (list (non_null location)))
             (fun _ -> locations_of_directives);
           field "args" ~typ:(non_null (list (non_null argument)))
             ~args:(including_deprecated ())
             ~resolve:(fun _ _ _ -> Directive.arguments) ]
         @ deprecation (fun _ -> None))
  in
  let root get shape =
    Option.map (fun (root : Shape.composite) -> some_named root.name) (get shape)
  in
  let schema =
    obj "__Schema"
      ~fields:
        [ text "description" (fun _ -> None);
          value "types"
            (non_null (list (non_null typ)))
            (fun shape ->
              List.map (fun (typ : Shape.named) -> some_named typ.name) (Shape.all shape));
          value "queryType" (non_null typ) (fun shape -> some_named (Shape.query shape).name);
          value "mutationType" typ (root Shape.mutation);
          value "subscriptionType" typ (root Shape.subscription);
          field "directives" ~typ:(non_null (list (non_null directive)))
            ~args:(including_deprecated ())
            ~resolve:(fun _ _ _ -> Directive.all) ]
  in
  [ value schema_field (non_null schema) (fun () -> Lazy.force described);
    field type_field ~typ
      ~args:Input.[ arg "name" ~typ:(non_null string) ]
      ~resolve:(fun _ () name ->
        Option.map
          (fun (typ : Shape.named) -> some_named typ.name)
          (Shape.find (Lazy.force described) name)) ]
