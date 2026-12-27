(** What a schema is made of. {!Schema} says what the parts mean. *)

open Schema_error
module Names = Map.Make (String)
module Name_set = Set.Make (String)

(** {1 Schemas} *)

(** One limit on a value: how to check it, the error when it does not hold, and
    how JSON Schema writes it. *)
type 'a rule = {
  holds : 'a -> bool;
  broken : code;
  keyword : string * Yojson.Safe.t;
  stops : bool;  (** When it does not hold, the rules after it are not looked at. *)
}

type 'a t =
  | Text : string rule list -> string t
  | Int : int rule list -> int t
  | Float : float rule list -> float t
  | Bool : bool t
  | Enum : 'a choices -> 'a t
  | Constant : constant -> unit t
  | Raw : Yojson.Safe.t t
  | File : Multipart.file t
  | List : { counts : int rule list; distinct : bool; item : 'a t } -> 'a list t
  | Nullable : 'a t -> 'a option t
  | Record : { fields : 'a fields; additional : bool } -> 'a t
  | Tagged : { tag : string; cases : 'a fields choices } -> 'a t
  | Any_of : { schemas : 'a t list; recursive : bool  (** One of them has a {!Recursive} in it. *) } -> 'a t
  | Map : ('a -> ('b, string) result) * 'a t -> 'b t
  | Recursive : 'a recursive -> 'a t

(** [allowed] is in the order of the declaration. *)
and 'a choices = { allowed : string list; by_name : 'a Names.t }

(** [body] is [None] only while {!recursive} runs. *)
and 'a recursive = { id : 'a Type.Id.t; name : string; mutable body : 'a t option }

and 'a fields = { names : Name_set.t; shape : 'a shape }

and _ shape =
  | Return : 'a -> 'a shape
  | Field : { name : string; schema : 'a t; default : 'a option; description : string option } -> 'a shape
  | Optional : { name : string; schema : 'a t; description : string option } -> 'a option shape
  | Both : 'a shape * 'b shape -> ('a * 'b) shape
  | Apply : ('a -> 'b) * 'a shape -> 'b shape

let body_of node =
  match node.body with
  | Some body -> body
  | None -> invalid_arg (Printf.sprintf "Schema.recursive: %S is used before it is complete" node.name)

(** {1 Builders} *)

let rule ?(stops = false) keyword to_json holds broken limit =
  Option.map
    (fun limit -> { holds = holds limit; broken = broken limit; keyword = (keyword, to_json limit); stops })
    limit

let int_json n : Yojson.Safe.t = `Int n
let float_json n : Yojson.Safe.t = `Float n
let string_json s : Yojson.Safe.t = `String s

(* The number of Unicode scalar values in a text that is UTF-8: every byte but
   those that continue a character. *)
let characters text =
  String.fold_left (fun count byte -> if Char.code byte land 0xC0 = 0x80 then count else count + 1) 0 text

let check_order what least most =
  match least, most with
  | Some least, Some most when least > most ->
    invalid_arg (what ^ ": the lower limit is above the upper one")
  | _, _ -> ()

(* The same for limits of a length. *)
let check_counts what least most =
  let least = Option.value least ~default:0 in
  if least < 0 then invalid_arg (what ^ ": the lower limit is below 0");
  check_order what (Some least) most

let string ?min_length ?max_length ?pattern ?format () =
  check_counts "Schema.string" min_length max_length;
  let text =
    Text
      (List.filter_map Fun.id
         [ rule "maxLength" int_json ~stops:true
             (fun max_length text -> characters text <= max_length)
             (fun max_length -> Too_long { max_length })
             max_length;
           rule "minLength" int_json
             (fun min_length text -> characters text >= min_length)
             (fun min_length -> Too_short { min_length })
             min_length;
           rule "pattern"
             (fun pattern -> string_json (Pattern.source pattern))
             Pattern.matches
             (fun pattern -> Wrong_pattern { pattern = Pattern.source pattern })
             (Option.map Pattern.compile pattern);
           rule "format"
             (fun format -> string_json (Text_format.name format))
             Text_format.matches
             (fun format -> Wrong_format format)
             format ])
  in
  match format with
  | Some `Uuid -> Map ((fun uuid -> Ok (String.lowercase_ascii uuid)), text)
  | Some (`Email | `Http_url | `Date | `Date_time) | None -> text

let positive what is_positive step =
  Option.iter
    (fun step -> if not (is_positive step) then invalid_arg (what ^ ": multiple_of has to be above 0"))
    step

let int ?minimum ?maximum ?multiple_of () =
  positive "Schema.int" (fun step -> step > 0) multiple_of;
  check_order "Schema.int" minimum maximum;
  Int
    (List.filter_map Fun.id
       [ rule "minimum" int_json
           (fun minimum n -> n >= minimum)
           (fun minimum -> Too_small { minimum = `Int minimum; exclusive = false })
           minimum;
         rule "maximum" int_json
           (fun maximum n -> n <= maximum)
           (fun maximum -> Too_large { maximum = `Int maximum; exclusive = false })
           maximum;
         rule "multipleOf" int_json
           (fun step n -> n mod step = 0)
           (fun step -> Not_multiple_of (`Int step))
           multiple_of ])

(* Decimal steps such as 0.01 have no exact [float], and neither have most of
   their multiples. The two and their quotient are each off by at most half an
   [epsilon] of their size, so the quotient of a multiple is within 1.5 of them
   of a whole number. *)
let is_multiple step n =
  let quotient = n /. step in
  Float.abs (quotient -. Float.round quotient) <= 2. *. Float.epsilon *. Float.abs quotient

let float ?minimum ?maximum ?exclusive_minimum ?exclusive_maximum ?multiple_of () =
  List.iter
    (Option.iter (fun limit ->
         if not (Float.is_finite limit) then invalid_arg "Schema.float: a limit is not a finite number"))
    [ minimum; maximum; exclusive_minimum; exclusive_maximum; multiple_of ];
  positive "Schema.float" (fun step -> step > 0.) multiple_of;
  check_order "Schema.float" minimum maximum;
  check_order "Schema.float" exclusive_minimum exclusive_maximum;
  Float
    (List.filter_map Fun.id
       [ rule "minimum" float_json
           (fun minimum n -> n >= minimum)
           (fun minimum -> Too_small { minimum = `Float minimum; exclusive = false })
           minimum;
         rule "maximum" float_json
           (fun maximum n -> n <= maximum)
           (fun maximum -> Too_large { maximum = `Float maximum; exclusive = false })
           maximum;
         rule "exclusiveMinimum" float_json
           (fun minimum n -> n > minimum)
           (fun minimum -> Too_small { minimum = `Float minimum; exclusive = true })
           exclusive_minimum;
         rule "exclusiveMaximum" float_json
           (fun maximum n -> n < maximum)
           (fun maximum -> Too_large { maximum = `Float maximum; exclusive = true })
           exclusive_maximum;
         rule "multipleOf" float_json is_multiple
           (fun step -> Not_multiple_of (`Float step))
           multiple_of ])

let bool = Bool
let const constant = Constant constant
let json = Raw
let file = File

let choices what named =
  let by_name =
    List.fold_left
      (fun found (name, value) ->
        if Names.mem name found then invalid_arg (Printf.sprintf "%s: %S is there twice" what name);
        Names.add name value found)
      Names.empty named
  in
  if Names.is_empty by_name then invalid_arg (what ^ ": the list is empty");
  { allowed = List.map fst named; by_name }

let enum named = Enum (choices "Schema.enum" named)

let list ?min_items ?max_items ?(unique_items = false) item =
  check_counts "Schema.list" min_items max_items;
  List
    { counts =
        List.filter_map Fun.id
          [ rule "minItems" int_json
              (fun min_items count -> count >= min_items)
              (fun min_items -> Too_few_items { min_items })
              min_items;
            rule "maxItems" int_json
              (fun max_items count -> count <= max_items)
              (fun max_items -> Too_many_items { max_items })
              max_items ];
      distinct = unique_items;
      item }

let nullable schema = Nullable schema
let map check schema = Map (check, schema)

(* Whether a value can have another one inside that is read with the same schema. *)
let rec has_recursion : type a. a t -> bool = function
  | Text _ | Int _ | Float _ | Bool | Enum _ | Constant _ | Raw | File -> false
  | List { item; _ } -> has_recursion item
  | Nullable schema -> has_recursion schema
  | Map (_, schema) -> has_recursion schema
  | Any_of { recursive; _ } -> recursive
  | Record { fields; _ } -> shape_has_recursion fields.shape
  | Tagged { cases; _ } -> Names.exists (fun _ fields -> shape_has_recursion fields.shape) cases.by_name
  | Recursive _ -> true

and shape_has_recursion : type a. a shape -> bool = function
  | Return _ -> false
  | Field { schema; _ } -> has_recursion schema
  | Optional { schema; _ } -> has_recursion schema
  | Both (one, other) -> shape_has_recursion one || shape_has_recursion other
  | Apply (_, shape) -> shape_has_recursion shape

let any_of = function
  | [] -> invalid_arg "Schema.any_of: the list is empty"
  | schemas -> Any_of { schemas; recursive = List.exists has_recursion schemas }

(** {2 Fields} *)

let return value = { names = Name_set.empty; shape = Return value }

let field ?default ?description name schema =
  { names = Name_set.singleton name; shape = Field { name; schema; default; description } }

let optional_field ?description name schema =
  { names = Name_set.singleton name; shape = Optional { name; schema; description } }

let ( let+ ) fields build = { fields with shape = Apply (build, fields.shape) }

let ( and+ ) one other =
  Option.iter
    (fun name -> invalid_arg (Printf.sprintf "Schema: the field %S is declared twice" name))
    (Name_set.choose_opt (Name_set.inter one.names other.names));
  { names = Name_set.union one.names other.names; shape = Both (one.shape, other.shape) }

let obj ?(additional = true) fields = Record { fields; additional }

let tagged tag cases =
  List.iter
    (fun (_, fields) ->
      if Name_set.mem tag fields.names then
        invalid_arg (Printf.sprintf "Schema.tagged: a case declares the field %S itself" tag))
    cases;
  Tagged { tag; cases = choices "Schema.tagged" cases }

(** {2 Names and recursion} *)

(* Whether reading a value with [schema] can come back to [id] with the same
   value, which would never end. A list and an object go on with a part of it.

   A schema that is still without a body is one around this one, and is looked at
   when it is complete: a way back that leads through it leads back to it too. *)
let rec returns_to : type a b. a Type.Id.t -> b t -> bool =
 fun id schema ->
  match schema with
  | Text _ | Int _ | Float _ | Bool | Enum _ | Constant _ | Raw | File | List _ | Record _ | Tagged _ -> false
  | Nullable schema -> returns_to id schema
  | Map (_, schema) -> returns_to id schema
  | Any_of { schemas; _ } -> List.exists (returns_to id) schemas
  | Recursive node ->
    Type.Id.uid node.id = Type.Id.uid id || Option.fold ~none:false ~some:(returns_to id) node.body

let definition_name = Pattern.compile "^[a-zA-Z0-9._-]+$"

let define fn name build =
  if not (Pattern.matches definition_name name) then
    invalid_arg (Printf.sprintf "%s: %S has other characters than letters, digits, . _ and -" fn name);
  let node = { id = Type.Id.make (); name; body = None } in
  let body = build (Recursive node) in
  node.body <- Some body;
  if returns_to node.id body then
    invalid_arg (Printf.sprintf "%s: %S contains itself outside of a field or a list" fn name);
  Recursive node

let recursive name build = define "Schema.recursive" name build
let named name schema = define "Schema.named" name (fun _ -> schema)
