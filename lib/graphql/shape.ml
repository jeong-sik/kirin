module Names = Map.Make (String)
module Name_set = Set.Make (String)

type typ = Graphql_parser.typ =
  | NamedType of string
  | ListType of typ
  | NonNullType of typ

type argument = {
  name : string;
  doc : string option;
  typ : typ;
  default : Input.value option;
  problem : Input.problem option;
}

type field = {
  name : string;
  doc : string option;
  deprecated : string option;
  typ : typ;
  args : argument list;
  read : (string * Input.value) list -> (unit, Input.problem) result;
}

type value = { name : string; doc : string option; deprecated : string option }

type kind =
  | Scalar
  | Enum of value list
  | Input of argument list
  | Object of { fields : field list; interfaces : string list }
  | Interface of { fields : field list; objects : string list }
  | Union of { objects : string list }

type named = { name : string; doc : string option; kind : kind }

type composite = {
  name : string;
  is_object : bool;
  fields : field Names.t;
  objects : Name_set.t;
}

type input =
  | Nullable : 'a option Input.typ -> input
  | Required : 'a Input.typ -> input

type t = {
  types : named Names.t;
  own : string list;
  added : string list;
  composites : composite Names.t;
  inputs : input Names.t;
  query : composite;
  mutation : composite option;
  subscription : composite option;
}

(* -- Types as text ------------------------------------------------------------------------- *)

let rec typ_to_string : typ -> string = function
  | NamedType name -> name
  | ListType typ -> "[" ^ typ_to_string typ ^ "]"
  | NonNullType typ -> typ_to_string typ ^ "!"

let rec name_of_typ : typ -> string = function
  | NamedType name -> name
  | ListType typ | NonNullType typ -> name_of_typ typ

let argument_to_string ({ name; typ; default; _ } : argument) =
  let default = Option.fold default ~none:"" ~some:(fun value -> " = " ^ Input.to_string value) in
  name ^ ": " ^ typ_to_string typ ^ default

let field_to_string ({ name; args; typ; _ } : field) =
  let args =
    match args with
    | [] -> ""
    | _ :: _ -> "(" ^ String.concat ", " (List.map argument_to_string args) ^ ")"
  in
  name ^ args ^ ": " ^ typ_to_string typ

(* Two types with one name have to be the same in this, and may differ in the rest. *)
let kind_to_string kind =
  let block items = " { " ^ String.concat "; " items ^ " }" in
  match kind with
  | Scalar -> "scalar"
  | Enum values -> "enum" ^ block (List.map (fun (value : value) -> value.name) values)
  | Input args -> "input" ^ block (List.map argument_to_string args)
  | Object { fields; _ } -> "type" ^ block (List.map field_to_string fields)
  | Interface { fields; objects } ->
    "interface" ^ block (List.map field_to_string fields) ^ " of " ^ String.concat ", " objects
  | Union { objects } -> "union of " ^ String.concat ", " objects

(* -- From the types with their functions --------------------------------------------------- *)

let rec typ_of_input : type a. a Input.typ -> typ = function
  | Scalar { name; _ } -> NamedType name
  | Enum { name; _ } -> NamedType name
  | Object { name; _ } -> NamedType name
  | List item -> ListType (typ_of_input item)
  | Non_null typ -> NonNullType (typ_of_input typ)

let rec typ_of_output : type ctx a. (ctx, a) Output.typ -> typ = function
  | Scalar { name; _ } -> NamedType name
  | Enum { name; _ } -> NamedType name
  | Object { name; _ } -> NamedType name
  | Abstract { name; _ } -> NamedType name
  | List item -> ListType (typ_of_output item)
  | Non_null typ -> NonNullType (typ_of_output typ)

let value_of (type a) ({ name; doc; deprecated; _ } : a Input.enum_value) : value =
  { name; doc; deprecated }

let argument_of (type a) ({ name; doc; typ; default } : a Input.arg) : argument =
  let problem =
    match Option.map (Input.read typ) default with
    | None | Some (Ok _) -> None
    | Some (Error problem) -> Some problem
  in
  { name; doc; typ = typ_of_input typ; default; problem }

let rec arguments_of : type r f. (r, f) Input.arg_list -> argument list = function
  | [] -> []
  | arg :: rest -> argument_of arg :: arguments_of rest

let field_of name doc deprecated typ args : field =
  { name;
    doc;
    deprecated;
    typ = typ_of_output typ;
    args = arguments_of args;
    read = (fun given -> Result.map (fun _apply -> ()) (Input.read_all args given)) }

let field_of_object (Output.Field { name; doc; deprecated; typ; args; _ }) =
  field_of name doc deprecated typ args

let field_of_interface (Output.Abstract_field { name; doc; deprecated; typ; args }) =
  field_of name doc deprecated typ args

let field_of_subscription (Output.Subscription_field { name; doc; deprecated; typ; args; _ }) =
  field_of name doc deprecated typ args

(* -- Everything that the fields lead to ---------------------------------------------------- *)

type found = {
  mutable found : named Names.t;
  mutable order : string list;  (* the newest first *)
  mutable arguments : input Names.t;
  seen : (int, unit) Hashtbl.t;
}

(* Types that contain themselves would never end. And a name is not enough to know them
   by: two types may have the same one, and what they lead to has to fit too. *)
let is_new found id =
  let id = Type.Id.uid id in
  let is_new = not (Hashtbl.mem found.seen id) in
  if is_new then Hashtbl.add found.seen id ();
  is_new

let add found name doc kind =
  match Names.find_opt name found.found with
  | None ->
    found.found <- Names.add name { name; doc; kind } found.found;
    found.order <- name :: found.order
  | Some known ->
    let known = kind_to_string known.kind and other = kind_to_string kind in
    if not (String.equal known other) then
      invalid_arg
        (Printf.sprintf "Kirin_graphql.schema: two different types are named %s: %s, and %s" name
           known other)

let rec add_input : type a. found -> a Input.typ -> unit =
 fun found typ ->
  let add_argument name typ = found.arguments <- Names.add name typ found.arguments in
  match typ with
  | Scalar { name; doc; _ } ->
    add found name doc Scalar;
    add_argument name (Nullable typ)
  | Enum { name; doc; values } ->
    add found name doc (Enum (List.map value_of values));
    add_argument name (Nullable typ)
  | Object { name; doc; id; fields; _ } ->
    if is_new found id then begin
      let fields = Lazy.force fields in
      add found name doc (Input (arguments_of fields));
      add_argument name (Nullable typ);
      add_inputs found fields
    end
  | List item -> add_input found item
  | Non_null typ -> add_input found typ

and add_inputs : type r f. found -> (r, f) Input.arg_list -> unit =
 fun found args ->
  match args with
  | [] -> ()
  | { typ; _ } :: rest ->
    add_input found typ;
    add_inputs found rest

let rec add_output : type ctx a. found -> (ctx, a) Output.typ -> unit =
 fun found typ ->
  match typ with
  | Scalar { name; doc; _ } -> add found name doc Scalar
  | Enum { name; doc; values } -> add found name doc (Enum (List.map value_of values))
  | Object obj -> add_object found obj
  | Abstract abstract -> add_abstract found abstract
  | List item -> add_output found item
  | Non_null typ -> add_output found typ

and add_object : type ctx src. found -> (ctx, src) Output.obj -> unit =
 fun found { name; doc; id; fields } ->
  if is_new found id then begin
    let fields = Lazy.force fields in
    add found name doc (Object { fields = List.map field_of_object fields; interfaces = [] });
    List.iter (add_field found) fields
  end

and add_field : type ctx src. found -> (ctx, src) Output.field -> unit =
 fun found (Field { typ; args; _ }) ->
  add_inputs found args;
  add_output found typ

and add_abstract : type ctx a. found -> (ctx, a) Output.abstract -> unit =
 fun found abstract ->
  if is_new found abstract.id then begin
    abstract.is_complete <- true;
    let objects = List.map (fun (Output.Member obj) -> obj.name) abstract.members in
    (match abstract.kind with
     | Union -> add found abstract.name abstract.doc (Union { objects })
     | Interface fields ->
       let fields = Lazy.force fields in
       add found abstract.name abstract.doc
         (Interface { fields = List.map field_of_interface fields; objects });
       List.iter
         (fun (Output.Abstract_field { typ; args; _ }) ->
           add_inputs found args;
           add_output found typ)
         fields);
    List.iter (fun (Output.Member obj) -> add_object found obj) abstract.members
  end

let subscription_name = "Subscription"

let add_subscriptions found fields =
  add found subscription_name None
    (Object { fields = List.map field_of_subscription fields; interfaces = [] });
  List.iter
    (fun (Output.Subscription_field { typ; args; _ }) ->
      add_inputs found args;
      add_output found typ)
    fields

(* -- Put together -------------------------------------------------------------------------- *)

(* Variables can have these types also when no argument has them: a scalar of the application
   may take whole objects with variables inside. *)
let built_in =
  Names.of_seq
    (List.to_seq
       [ ("String", Nullable Input.string);
         ("Int", Nullable Input.int);
         ("Float", Nullable Input.float);
         ("Boolean", Nullable Input.bool);
         ("ID", Nullable Input.id) ])

(* An interface knows its objects. Here the objects get to know their interfaces. *)
let with_interfaces order types =
  let interfaces name =
    List.filter
      (fun candidate ->
        match (Names.find candidate types).kind with
        | Interface { objects; _ } -> List.mem name objects
        | Scalar | Enum _ | Input _ | Object _ | Union _ -> false)
      order
  in
  Names.map
    (fun (named : named) ->
      match named.kind with
      | Object { fields; _ } ->
        { named with kind = Object { fields; interfaces = interfaces named.name } }
      | Scalar | Enum _ | Input _ | Interface _ | Union _ -> named)
    types

(* Every object has it. *)
let typename : field =
  { name = "__typename";
    doc = None;
    deprecated = None;
    typ = NonNullType (NamedType "String");
    args = [];
    read = (fun _ -> Ok ()) }

let by_name fields =
  List.fold_left
    (fun by_name (field : field) -> Names.add field.name field by_name)
    Names.empty (typename :: fields)

let composite_of ({ name; kind; _ } : named) =
  match kind with
  | Object { fields; _ } ->
    Some { name; is_object = true; fields = by_name fields; objects = Name_set.singleton name }
  | Interface { fields; objects } ->
    Some
      { name; is_object = false; fields = by_name fields; objects = Name_set.of_list objects }
  | Union { objects } ->
    Some { name; is_object = false; fields = by_name []; objects = Name_set.of_list objects }
  | Scalar | Enum _ | Input _ -> None

let describe ~(query : (_, _) Output.obj) ~(mutation : (_, _) Output.obj option) ~subscriptions
    ~introspection =
  let found =
    { found = Names.empty; order = []; arguments = built_in; seen = Hashtbl.create 64 }
  in
  add_object found query;
  Option.iter (add_object found) mutation;
  Option.iter (add_subscriptions found) subscriptions;
  let own = List.rev found.order in
  found.order <- [];
  List.iter (add_field found) introspection;
  let types = with_interfaces own found.found in
  let composites = Names.filter_map (fun _ named -> composite_of named) types in
  let composite name = Names.find name composites in
  let query =
    let query = composite query.name in
    let add fields (field : field) = Names.add field.name field fields in
    { query with
      fields = List.fold_left add query.fields (List.map field_of_object introspection) }
  in
  { types;
    own;
    added = List.rev found.order;
    composites = Names.add query.name query composites;
    inputs = found.arguments;
    query;
    mutation = Option.map (fun (mutation : (_, _) Output.obj) -> composite mutation.name) mutation;
    subscription = Option.map (fun _ -> composite subscription_name) subscriptions }

(* -- Looking things up --------------------------------------------------------------------- *)

let find t name = Names.find_opt name t.types
let named t names = List.map (fun name -> Names.find name t.types) names
let own t = named t t.own
let all t = named t (t.own @ t.added)
let composite t name = Names.find_opt name t.composites
let query t = t.query
let mutation t = t.mutation
let subscription t = t.subscription

let rec input t : typ -> input option = function
  | NamedType name -> Names.find_opt name t.inputs
  | ListType typ -> (
      match input t typ with
      | Some (Nullable typ) -> Some (Nullable (Input.list typ))
      | Some (Required typ) -> Some (Nullable (Input.list typ))
      | None -> None)
  | NonNullType typ -> (
      match input t typ with
      | Some (Nullable typ) -> Some (Required (Input.non_null typ))
      (* The parser lets [Int!!] through. *)
      | Some (Required _) | None -> None)
