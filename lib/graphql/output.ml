type 'ctx info = {
  ctx : 'ctx;
  wants : string list -> bool;
}

type (_, _) typ =
  | Scalar : {
      name : string;
      doc : string option;
      write : 'a -> (Yojson.Safe.t, string) result;
    }
      -> ('ctx, 'a option) typ
  | Enum : {
      name : string;
      doc : string option;
      values : 'a Input.enum_value list;
    }
      -> ('ctx, 'a option) typ
  | Object : ('ctx, 'src) obj -> ('ctx, 'src option) typ
  | Abstract : ('ctx, 'a) abstract -> ('ctx, ('ctx, 'a) abstract_value option) typ
  | List : ('ctx, 'a) typ -> ('ctx, 'a list option) typ
  | Non_null : ('ctx, 'a option) typ -> ('ctx, 'a) typ

and ('ctx, 'src) obj = {
  name : string;
  doc : string option;
  id : 'src Type.Id.t;
  fields : ('ctx, 'src) field list Lazy.t;
}

and ('ctx, 'src) field =
  | Field : {
      name : string;
      doc : string option;
      deprecated : string option;
      typ : ('ctx, 'a) typ;
      args : ('r, 'f) Input.arg_list;
      resolve : 'ctx info -> 'src -> 'f;
      result : 'r -> ('a, Error.t) result;
    }
      -> ('ctx, 'src) field

and ('ctx, 'a) abstract = {
  name : string;
  doc : string option;
  id : 'a Type.Id.t;
  kind : kind;
  mutable members : 'ctx member list;
  mutable is_complete : bool;
}

and kind =
  | Union
  | Interface of abstract_field list Lazy.t

and 'ctx member = Member : ('ctx, 'src) obj -> 'ctx member

and abstract_field =
  | Abstract_field : {
      name : string;
      doc : string option;
      deprecated : string option;
      typ : ('ctx, 'a) typ;
      args : ('a, 'f) Input.arg_list;
    }
      -> abstract_field

and ('ctx, 'a) abstract_value =
  | Abstract_value : ('ctx, 'src) obj * 'src -> ('ctx, 'a) abstract_value

type ('ctx, 'a) abstract_typ = ('ctx, ('ctx, 'a) abstract_value option) typ

type 'ctx subscription_field =
  | Subscription_field : {
      name : string;
      doc : string option;
      deprecated : string option;
      typ : ('ctx, 'a) typ;
      args : (('a -> unit) -> (unit, Error.t) result, 'f) Input.arg_list;
      resolve : 'ctx info -> 'f;
    }
      -> 'ctx subscription_field

(* -- Scalars and enums --------------------------------------------------------------------- *)

(* What a client could not read. JSON has neither [nan] nor an infinity, and is UTF-8. *)
let rec unreadable : Yojson.Safe.t -> string option = function
  | `Float number when not (Float.is_finite number) ->
    Some (Printf.sprintf "JSON has no %f" number)
  | `String text -> unreadable_text text
  | `List values -> List.find_map unreadable values
  | `Assoc fields ->
    let in_field (name, value) =
      match unreadable_text name with
      | Some _ as why -> why
      | None -> unreadable value
    in
    List.find_map in_field fields
  | `Null | `Bool _ | `Int _ | `Intlit _ | `Float _ -> None

and unreadable_text text =
  if String.is_valid_utf_8 text then None else Some "a text is not valid UTF-8"

let written json =
  match unreadable json with
  | None -> Ok json
  | Some why -> Error why

let scalar ?doc name ~coerce =
  Scalar { name; doc; write = (fun value -> written (coerce value)) }

let string = Scalar { name = "String"; doc = None; write = (fun text -> written (`String text)) }
let id = Scalar { name = "ID"; doc = None; write = (fun text -> written (`String text)) }
let float = Scalar { name = "Float"; doc = None; write = (fun f -> written (`Float f)) }
let bool = Scalar { name = "Boolean"; doc = None; write = (fun b -> Ok (`Bool b)) }

let int =
  Scalar
    { name = "Int";
      doc = None;
      write =
        (fun i ->
          if Input.is_int32 i then Ok (`Int i)
          else Error (Printf.sprintf "%d needs more than the 32 bits of an Int" i)) }

let enum ?doc name ~values = Enum { name; doc; values }

(* -- Lists and null ------------------------------------------------------------------------ *)

let list item = List item

let is_nullable : type ctx a. (ctx, a) typ -> bool = function
  | Non_null _ -> false
  | Scalar _ | Enum _ | Object _ | Abstract _ | List _ -> true

let non_null typ =
  if is_nullable typ then Non_null typ
  else invalid_arg "Kirin_graphql.non_null: this type is never null already"

(* -- Objects ------------------------------------------------------------------------------- *)

let field ?doc ?deprecated name ~typ ~args ~resolve =
  Field { name; doc; deprecated; typ; args; resolve; result = Result.ok }

let io_field ?doc ?deprecated name ~typ ~args ~resolve =
  Field { name; doc; deprecated; typ; args; resolve; result = Fun.id }

let object_ ?doc name fields : _ obj = { name; doc; id = Type.Id.make (); fields }
let obj ?doc name ~fields = Object (object_ ?doc name (Lazy.from_val fields))
let root name fields = object_ name (Lazy.from_val fields)

(* -- Unions and interfaces ----------------------------------------------------------------- *)

let abstract ?doc name kind =
  Abstract { name; doc; id = Type.Id.make (); kind; members = []; is_complete = false }

let union ?doc name = abstract ?doc name Union

let abstract_field ?doc ?deprecated name ~typ ~args =
  Abstract_field { name; doc; deprecated; typ; args }

let interface ?doc name ~fields =
  let rec made = lazy (abstract ?doc name (Interface (lazy (fields (Lazy.force made))))) in
  Lazy.force made

let not_these () =
  invalid_arg "Kirin_graphql.add_type: it takes a union or an interface, and an object"

let abstract_of : type ctx a. (ctx, a) abstract_typ -> (ctx, a) abstract = function
  | Abstract abstract -> abstract
  | Scalar _ | Enum _ | Object _ | Non_null _ -> not_these ()

let object_of : type ctx src. (ctx, src option) typ -> (ctx, src) obj = function
  | Object obj -> obj
  | Scalar _ | Enum _ | Abstract _ | List _ | Non_null _ -> not_these ()

let add_type abstract_typ typ =
  let abstract = abstract_of abstract_typ and obj = object_of typ in
  if abstract.is_complete then
    invalid_arg
      (Printf.sprintf "Kirin_graphql.add_type: %s is in a schema already, so %s comes too late"
         abstract.name obj.name);
  abstract.members <- abstract.members @ [ Member obj ];
  fun value -> Abstract_value (obj, value)

(* -- Types that contain themselves --------------------------------------------------------- *)

type 'a fixpoint = {
  obj :
    'ctx 'src.
    ?doc:string -> string -> fields:('a -> ('ctx, 'src) field list) -> ('ctx, 'src option) typ;
  interface :
    'ctx 'b.
    ?doc:string -> string -> fields:('a -> abstract_field list) -> ('ctx, 'b) abstract_typ;
}

let fix f =
  let rec recursive =
    { obj =
        (fun ?doc name ~fields ->
          Object (object_ ?doc name (lazy (fields (Lazy.force made)))));
      interface =
        (fun ?doc name ~fields ->
          abstract ?doc name (Interface (lazy (fields (Lazy.force made))))) }
  and made = lazy (f recursive) in
  Lazy.force made

(* -- Subscriptions ------------------------------------------------------------------------- *)

let subscription_field ?doc ?deprecated name ~typ ~args ~resolve =
  Subscription_field { name; doc; deprecated; typ; args; resolve }
