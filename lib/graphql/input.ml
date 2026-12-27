type value = Graphql_parser.const_value

type 'a enum_value = {
  name : string;
  doc : string option;
  deprecated : string option;
  value : 'a;
}

type _ typ =
  | Scalar : {
      name : string;
      doc : string option;
      coerce : value -> ('a, string) result;
    }
      -> 'a option typ
  | Enum : { name : string; doc : string option; values : 'a enum_value list } -> 'a option typ
  | Object : {
      name : string;
      doc : string option;
      id : 'a Type.Id.t;
      fields : ('a, 'f) arg_list Lazy.t;
      coerce : 'f;
    }
      -> 'a option typ
  | List : 'a typ -> 'a list option typ
  | Non_null : 'a option typ -> 'a typ

and 'a arg = {
  name : string;
  doc : string option;
  typ : 'a typ;
  default : value option;
}

and (_, _) arg_list =
  | [] : ('r, 'r) arg_list
  | ( :: ) : 'a arg * ('r, 'f) arg_list -> ('r, 'a -> 'f) arg_list

(* From here on [] and :: are those of a list again, where the type does not say something
   else. *)
type nonrec 'a list = 'a list = [] | ( :: ) of 'a * 'a list

(* -- Making them --------------------------------------------------------------------------- *)

let enum_value ?doc ?deprecated name ~value : _ enum_value = { name; doc; deprecated; value }

let is_int32 i = i >= -0x8000_0000 && i <= 0x7fff_ffff

(* In a message for the client. What it has sent may be long, so only the kind is named. *)
let found : value -> string = function
  | `Null -> "null"
  | `Int i -> string_of_int i
  | `Float f -> Printf.sprintf "%g" f
  | `Bool b -> string_of_bool b
  | `String _ -> "a text"
  | `Enum _ -> "a name without quotation marks"
  | `List _ -> "a list"
  | `Assoc _ -> "an object"

let unexpected value = Error ("found " ^ found value)

let string =
  Scalar
    { name = "String";
      doc = None;
      coerce = (function `String text -> Ok text | value -> unexpected value) }

let int =
  Scalar
    { name = "Int";
      doc = None;
      coerce =
        (function
        | `Int i when is_int32 i -> Ok i
        | `Int i -> Error (Printf.sprintf "%d needs more than 32 bits" i)
        | value -> unexpected value) }

let float =
  Scalar
    { name = "Float";
      doc = None;
      coerce =
        (function
        | `Float f -> Ok f
        | `Int i -> Ok (float_of_int i)
        | value -> unexpected value) }

let bool =
  Scalar
    { name = "Boolean";
      doc = None;
      coerce = (function `Bool b -> Ok b | value -> unexpected value) }

let id_name = "ID"

let id =
  Scalar
    { name = id_name;
      doc = None;
      coerce =
        (function
        | `String text -> Ok text
        | `Int i -> Ok (string_of_int i)
        | value -> unexpected value) }

let scalar ?doc name ~coerce = Scalar { name; doc; coerce }
let enum ?doc name ~values = Enum { name; doc; values }
let object_ ?doc name ~fields ~coerce = Object { name; doc; id = Type.Id.make (); fields; coerce }
let obj ?doc name ~fields ~coerce = object_ ?doc name ~fields:(Lazy.from_val fields) ~coerce
let list item = List item

let is_nullable : type a. a typ -> bool = function
  | Non_null _ -> false
  | Scalar _ | Enum _ | Object _ | List _ -> true

let non_null typ =
  if is_nullable typ then Non_null typ
  else invalid_arg "Kirin_graphql.Arg.non_null: this type is never null already"

let arg ?doc name ~typ = { name; doc; typ; default = None }
let arg' ?doc name ~typ ~default = { name; doc; typ = non_null typ; default = Some default }

type 'a fixpoint = {
  obj :
    'b 'f. ?doc:string -> string -> fields:('a -> ('b, 'f) arg_list) -> coerce:'f -> 'b option typ;
}

let fix f =
  let rec recursive =
    { obj =
        (fun ?doc name ~fields ~coerce ->
          object_ ?doc name ~fields:(lazy (fields (Lazy.force made))) ~coerce) }
  and made = lazy (f recursive) in
  Lazy.force made

(* -- Reading values ------------------------------------------------------------------------ *)

type problem = { at : step list; what : string }
and step = Field of string | Item of int

let place outside at =
  let add text = function
    | Field name -> if String.equal text "" then name else text ^ "." ^ name
    | Item index -> Printf.sprintf "%s[%d]" text index
  in
  List.fold_left add outside (List.rev at)

let ( let* ) = Result.bind
let wrong at what = Error { at; what }
let invalid at name why = wrong at (Printf.sprintf "is not a valid %s: %s" name why)

let rec names : type r f. (r, f) arg_list -> string list = function
  | [] -> []
  | { name; _ } :: rest -> name :: names rest

let absent : type a. step list -> a typ -> (a, problem) result =
 fun at typ ->
  match typ with
  | Non_null _ -> wrong at "is required"
  | Scalar _ -> Ok None
  | Enum _ -> Ok None
  | Object _ -> Ok None
  | List _ -> Ok None

(* An object that has a name twice may mean either of them. *)
let check_names at ~known given =
  let rec check seen = function
    | [] -> Ok ()
    | (name, _) :: rest ->
      if not (List.mem name known) then wrong at (Printf.sprintf "has no field %S" name)
      else if List.mem name seen then wrong at (Printf.sprintf "has the field %S twice" name)
      else check (name :: seen) rest
  in
  check [] given

let rec read_at : type a. step list -> a typ -> value -> (a, problem) result =
 fun at typ value ->
  match typ, value with
  | Non_null typ, _ -> (
      let* value = read_at at typ value in
      match value with
      | Some value -> Ok value
      | None -> wrong at "must not be null")
  | Scalar _, `Null -> Ok None
  | Enum _, `Null -> Ok None
  | Object _, `Null -> Ok None
  | List _, `Null -> Ok None
  | Scalar { name; coerce; _ }, _ -> (
      match coerce value with
      | Ok value -> Ok (Some value)
      | Error why -> invalid at name why)
  | Enum { name; values; _ }, `Enum given -> (
      match List.find_opt (fun (v : _ enum_value) -> String.equal v.name given) values with
      | Some { value; _ } -> Ok (Some value)
      | None -> invalid at name (Printf.sprintf "it has no value %S" given))
  | Enum { name; _ }, _ -> invalid at name ("found " ^ found value)
  | Object { fields; coerce; _ }, `Assoc given ->
    let fields = Lazy.force fields in
    let* () = check_names at ~known:(names fields) given in
    let* apply = read_all_at at fields given in
    Ok (Some (apply coerce))
  | Object { name; _ }, _ -> invalid at name ("found " ^ found value)
  | List item, `List values ->
    let* values = read_items at item values in
    Ok (Some values)
  | List item, _ ->
    let* value = read_at at item value in
    Ok (Some [ value ])

(* A list in a variable can have a million items, so this does not call itself for the rest
   of the list on the stack. *)
and read_items : type a. step list -> a typ -> value list -> (a list, problem) result =
 fun at item values ->
  let rec go index before = function
    | [] -> Ok (List.rev before)
    | value :: rest ->
      let* value = read_at (Item index :: at) item value in
      go (index + 1) (value :: before) rest
  in
  go 0 [] values

and read_all_at :
    type r f. step list -> (r, f) arg_list -> (string * value) list -> (f -> r, problem) result =
 fun at args given ->
  match args with
  | [] -> Ok (fun result -> result)
  | { name; typ; default; _ } :: rest ->
    let at_arg = Field name :: at in
    let* value =
      match List.assoc_opt name given, default with
      | Some value, _ | None, Some value -> read_at at_arg typ value
      | None, None -> absent at_arg typ
    in
    let* apply = read_all_at at rest given in
    Ok (fun f -> apply (f value))

let read typ value = read_at [] typ value
let read_all args given = read_all_at [] args given

(* An [int] has room for each of these, and nothing is lost. *)
let is_exact_int f = Float.is_integer f && Float.abs f < 0x1p62

let rec of_plain_json : Yojson.Safe.t -> value = function
  | `Null -> `Null
  | `Bool b -> `Bool b
  | `Int i -> `Int i
  | `Intlit digits -> `Float (float_of_string digits)
  | `Float f -> if is_exact_int f then `Int (int_of_float f) else `Float f
  | `String text -> `String text
  | `List values -> `List (List.map of_plain_json values)
  | `Assoc fields -> `Assoc (List.map (fun (name, json) -> (name, of_plain_json json)) fields)

let rec of_json : type a. a typ -> Yojson.Safe.t -> value =
 fun typ json ->
  match typ, json with
  | _, `Null -> `Null
  | Non_null typ, _ -> of_json typ json
  | Enum _, `String name -> `Enum name
  | Scalar { name; _ }, `Intlit digits when String.equal name id_name -> `String digits
  | List item, `List values -> `List (List.map (of_json item) values)
  | List item, _ -> of_json item json
  | Object { fields; _ }, `Assoc given ->
    let fields = Lazy.force fields in
    `Assoc (List.map (fun (name, json) -> (name, field_of_json fields name json)) given)
  | (Scalar _ | Enum _ | Object _), _ -> of_plain_json json

and field_of_json : type r f. (r, f) arg_list -> string -> Yojson.Safe.t -> value =
 fun fields name json ->
  match fields with
  | [] -> of_plain_json json
  | field :: rest ->
    if String.equal field.name name then of_json field.typ json else field_of_json rest name json

(* -- For the schema ------------------------------------------------------------------------ *)

let rec to_string : value -> string = function
  | `Enum name -> name
  | `List values -> "[" ^ String.concat ", " (List.map to_string values) ^ "]"
  | `Assoc fields ->
    let field (name, value) = name ^ ": " ^ to_string value in
    "{" ^ String.concat ", " (List.map field fields) ^ "}"
  | (`Null | `Int _ | `Float _ | `String _ | `Bool _) as value -> Yojson.Safe.to_string value
