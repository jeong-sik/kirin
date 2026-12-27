let wrong where format =
  Printf.ksprintf
    (fun what -> invalid_arg (Printf.sprintf "Kirin_graphql.schema: %s %s" where what))
    format

(* -- Names --------------------------------------------------------------------------------- *)

let is_digit = function '0' .. '9' -> true | _ -> false

let is_name_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
  | _ -> false

let is_name text =
  text <> "" && String.for_all is_name_char text && not (is_digit text.[0])

let check_name where name =
  if not (is_name name) then wrong where "has the name %S, which GraphQL does not allow" name;
  if String.starts_with ~prefix:"__" name then
    wrong where "has the name %s, but two underscores are for the introspection" name

let first_repeated names =
  let rec find = function
    | name :: (next :: _ as rest) -> if String.equal name next then Some name else find rest
    | [ _ ] | [] -> None
  in
  find (List.sort String.compare names)

(* [names] are those of what [where] consists of, such as its fields. *)
let check_names where ~of_:what names =
  if names = [] then wrong where "has no %s" what;
  List.iter (check_name where) names;
  Option.iter (fun name -> wrong where "has %s twice" name) (first_repeated names)

(* -- Arguments and fields ------------------------------------------------------------------ *)

let check_default where (argument : Shape.argument) =
  Option.iter
    (fun ({ at; what } : Input.problem) ->
      wrong where "has a default that does not fit: %s %s" (Input.place argument.name at) what)
    argument.problem

let names_of_arguments = List.map (fun (argument : Shape.argument) -> argument.name)
let names_of_fields = List.map (fun (field : Shape.field) -> field.name)

let check_field where (field : Shape.field) =
  let where = where ^ "." ^ field.name in
  if field.args <> [] then check_names where ~of_:"arguments" (names_of_arguments field.args);
  List.iter (check_default where) field.args

let check_fields where fields =
  check_names where ~of_:"fields" (names_of_fields fields);
  List.iter (check_field where) fields

(* -- Interfaces ---------------------------------------------------------------------------- *)

let is_one_of shape name abstract =
  match Shape.composite shape abstract with
  | Some { is_object = false; objects; _ } -> Shape.Name_set.mem name objects
  | Some { is_object = true; _ } | None -> false

(* Whether every value of [typ] is one that [promised] allows. *)
let rec keeps shape (typ : Shape.typ) (promised : Shape.typ) =
  match typ, promised with
  | NonNullType typ, (NonNullType promised | promised) -> keeps shape typ promised
  | ListType typ, ListType promised -> keeps shape typ promised
  | NamedType name, NamedType promised ->
    String.equal name promised || is_one_of shape name promised
  | NamedType _, (ListType _ | NonNullType _) | ListType _, (NamedType _ | NonNullType _) ->
    false

let is_required ({ typ; default; _ } : Shape.argument) =
  match typ, default with
  | NonNullType _, None -> true
  | NonNullType _, Some _ | (NamedType _ | ListType _), _ -> false

let find_argument name = List.find_opt (fun (a : Shape.argument) -> String.equal a.name name)

let check_promised shape where interface (field : Shape.field) (promised : Shape.field) =
  let where = where ^ "." ^ field.name in
  let text = Shape.typ_to_string in
  if not (keeps shape field.typ promised.typ) then
    wrong where "is a %s, but the interface %s promises a %s" (text field.typ) interface
      (text promised.typ);
  List.iter
    (fun (argument : Shape.argument) ->
      match find_argument argument.name field.args with
      | Some { typ; _ } when typ = argument.typ -> ()
      | Some _ | None ->
        wrong where "has no argument %s of the type %s, but the interface %s promises one"
          argument.name (text argument.typ) interface)
    promised.args;
  List.iter
    (fun (argument : Shape.argument) ->
      if is_required argument && Option.is_none (find_argument argument.name promised.args) then
        wrong where "requires the argument %s, which the interface %s does not know" argument.name
          interface)
    field.args

let check_interface shape where fields interface =
  match Shape.find shape interface with
  | Some { kind = Interface { fields = promised; _ }; _ } ->
    List.iter
      (fun (promise : Shape.field) ->
        match
          List.find_opt (fun (f : Shape.field) -> String.equal f.name promise.name) fields
        with
        | Some field -> check_promised shape where interface field promise
        | None ->
          wrong where "has no field %s, but its interface %s promises it" promise.name interface)
      promised
  | Some { kind = Scalar | Enum _ | Input _ | Object _ | Union _; _ } | None -> ()

(* -- Types --------------------------------------------------------------------------------- *)

(* A document could not tell them from other values. *)
let not_for_enums = [ "true"; "false"; "null" ]

let check_type shape ({ name; kind; _ } : Shape.named) =
  check_name "a type" name;
  match kind with
  | Scalar -> ()
  | Enum values ->
    let names = List.map (fun (value : Shape.value) -> value.name) values in
    check_names name ~of_:"values" names;
    List.iter
      (fun value -> if List.mem value names then wrong name "cannot have the value %s" value)
      not_for_enums
  | Input fields ->
    check_names name ~of_:"fields" (names_of_arguments fields);
    List.iter (check_default name) fields
  | Object { fields; interfaces } ->
    check_fields name fields;
    List.iter (check_interface shape name fields) interfaces
  | Interface { fields; objects } ->
    check_fields name fields;
    if objects <> [] then check_names name ~of_:"objects" objects
  | Union { objects } -> check_names name ~of_:"objects" objects

let check shape = List.iter (check_type shape) (Shape.own shape)
