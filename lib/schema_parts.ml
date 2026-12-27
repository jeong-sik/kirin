(** What is known about the values of a schema before there is one. *)

open Schema_type

(** A schema whose values do not matter where it is used. *)
type any = Any : 'a t -> any

(** {1 The fields} *)

type field = {
  name : string;
  schema : any;
  is_required : bool;
  description : string option;
}

(** In the order of the declaration. *)
let rec fields_of : type a. a shape -> field list = function
  | Return _ -> []
  | Field { name; schema; default; description } ->
    [ { name; schema = Any schema; is_required = Option.is_none default; description } ]
  | Optional { name; schema; description } ->
    [ { name; schema = Any schema; is_required = false; description } ]
  | Both (one, other) ->
    let one = fields_of one in
    one @ fields_of other
  | Apply (_, shape) -> fields_of shape

let fields { shape; names = _ } = fields_of shape

(** {1 In a form}

    What {!Schema_decode.pairs} takes for a value. *)

type single =
  | Plain of { has_type : bool }
      (** The text itself. JSON Schema says no [type] of a union, and then OpenAPI takes it
          for a file unless it is told that it is a text. *)
  | Json_text
  | Upload

(** The [Content-Type] of a part that is {!Plain}. *)
let plain_type = "text/plain"

(** One of them, or one for each item of a list. *)
type carried = One of single | Each of single

(** Why nothing can be said for all values of a schema. *)
type obstacle =
  | Null  (** [null] is one of them. In a form, an empty text stands for it. *)
  | Mixed  (** Some are carried in one way, and some in another one. *)

(* What the branches of a union have in common. *)
let common = function
  | first :: rest when List.for_all (( = ) first) rest -> first
  | branches -> if List.mem (Error Null) branches then Error Null else Error Mixed

let in_union = function
  | Plain _ -> Plain { has_type = false }
  | (Json_text | Upload) as single -> single

(* This ends for a recursive schema, too: only through a list or an object can it
   come back to itself, and here both are the end. *)
let rec single : type a. a t -> (single, obstacle) result = function
  | Text _ | Int _ | Float _ | Bool | Enum _ | Constant _ -> Ok (Plain { has_type = true })
  | Raw | Record _ | Tagged _ | List _ -> Ok Json_text
  | File -> Ok Upload
  | Nullable _ -> Error Null
  | Map (_, schema) -> single schema
  | Any_of { schemas; recursive = _ } ->
    common (List.map (fun schema -> Result.map in_union (single schema)) schemas)
  | Recursive node -> single (body_of node)

let rec carried : type a. a t -> (carried, obstacle) result =
 fun schema ->
  match schema with
  | List { item; counts = _; distinct = _ } -> Result.map (fun item -> Each item) (single item)
  | Map (_, schema) -> carried schema
  | Any_of { schemas; recursive = _ } ->
    let branch schema =
      Result.map
        (function One value -> One (in_union value) | Each item -> Each (in_union item))
        (carried schema)
    in
    common (List.map branch schemas)
  | Recursive node -> carried (body_of node)
  | Text _ | Int _ | Float _ | Bool | Enum _ | Constant _ | Raw | Record _ | Tagged _ | File | Nullable _ ->
    Result.map (fun value -> One value) (single schema)

(** {1 What can be in it} *)

(** Whether [null] is a value of the schema. *)
let rec has_null : type a. a t -> bool = function
  | Nullable _ -> true
  | Map (_, schema) -> has_null schema
  | Any_of { schemas; _ } -> List.exists has_null schemas
  | Recursive node -> has_null (body_of node)
  | Text _ | Int _ | Float _ | Bool | Enum _ | Constant _ | Raw | File | List _ | Record _ | Tagged _ -> false

(** Whether an empty text or an empty list is a value of the schema. *)
let rec has_empty : type a. a t -> bool = function
  | Text rules -> List.for_all (fun rule -> rule.holds "") rules
  | Enum { allowed; by_name = _ } -> List.mem "" allowed
  | Constant constant -> constant = `String ""
  | List { counts; item = _; distinct = _ } -> List.for_all (fun rule -> rule.holds 0) counts
  | Raw -> true
  | Nullable schema -> has_empty schema
  | Map (_, schema) -> has_empty schema
  | Any_of { schemas; recursive = _ } -> List.exists has_empty schemas
  | Recursive node -> has_empty (body_of node)
  | Int _ | Float _ | Bool | File | Record _ | Tagged _ -> false

(** Whether a file can be somewhere in a value. *)
let has_file schema =
  let seen = ref [] in
  let rec in_schema : type a. a t -> bool = function
    | File -> true
    | Text _ | Int _ | Float _ | Bool | Enum _ | Constant _ | Raw -> false
    | List { item; _ } -> in_schema item
    | Nullable schema -> in_schema schema
    | Map (_, schema) -> in_schema schema
    | Any_of { schemas; _ } -> List.exists in_schema schemas
    | Record { fields; _ } -> in_shape fields.shape
    | Tagged { cases; _ } -> Names.exists (fun _ fields -> in_shape fields.shape) cases.by_name
    | Recursive node ->
      let id = Type.Id.uid node.id in
      if List.mem id !seen then false
      else begin
        seen := id :: !seen;
        in_schema (body_of node)
      end
  and in_shape : type a. a shape -> bool =
   fun shape -> List.exists (fun { schema = Any schema; _ } -> in_schema schema) (fields_of shape)
  in
  in_schema schema
