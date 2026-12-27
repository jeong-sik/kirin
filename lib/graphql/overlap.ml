module Names = Shape.Names

(* What is asked for under each name of the answer. *)
type set = group Names.t

(* Every object can be one of a union or an interface. So what is asked of these meets what
   is asked of any object, and what is asked of two different objects never meets. *)
and group = {
  abstract : part option;
  objects : part Names.t;  (* by the type of the object *)
}

(* Fields that have to be one. *)
and part = {
  field : string;
  arguments : Graphql_parser.value;
  size : int;
  below : set;
}

type t = { shape : Shape.t; comparisons : Budget.t }

let max_comparisons = 1_000_000
let too_many = "Too many fields have the same names in the answer"

(* The order of arguments, and of the fields in an object, means nothing. *)
let rec in_order : Graphql_parser.value -> Graphql_parser.value = function
  | `Assoc fields ->
    let fields = List.map (fun (name, value) -> (name, in_order value)) fields in
    `Assoc (List.sort (fun (one, _) (other, _) -> String.compare one other) fields)
  | `List values -> `List (List.map in_order values)
  | (`Null | `Int _ | `Float _ | `String _ | `Bool _ | `Enum _ | `Variable _) as value -> value

let check_same t key one other =
  Budget.spend t.comparisons (1 + min one.size other.size);
  if not (String.equal one.field other.field) then
    Refusal.refuse Invalid
      "The fields %s and %s would both be %s in the answer: one of them needs another alias"
      one.field other.field key;
  if one.arguments <> other.arguments then
    Refusal.refuse Invalid
      "The field %s is there with different arguments: one of them needs an alias" key

(* -- One set of all fields ----------------------------------------------------------------- *)

(* [Validation] has found all these names before. *)
let type_of_fragment t name = Option.get (Shape.composite t.shape name)
let field_of (parent : Shape.composite) name = Names.find name parent.fields

let rec add t (parent : Shape.composite) set (selection : Document.selection) =
  match selection with
  | Fragment { on; below; _ } ->
    let parent = Option.fold on ~none:parent ~some:(type_of_fragment t) in
    List.fold_left (add t parent) set below
  | Field { key; name; arguments; below; _ } ->
    let size =
      List.fold_left (fun sum (_, value) -> sum + Budget.size Invalid value) 0 arguments
    in
    let part =
      { field = name; arguments = in_order (`Assoc arguments); size; below = Names.empty }
    in
    let add_to known =
      Option.iter (fun known -> check_same t key known part) known;
      let known = Option.value known ~default:part in
      match Shape.composite t.shape (Shape.name_of_typ (field_of parent name).typ) with
      | None -> Some known
      | Some inside -> Some { known with below = List.fold_left (add t inside) known.below below }
    in
    Names.update key
      (fun group ->
        let group = Option.value group ~default:{ abstract = None; objects = Names.empty } in
        if parent.is_object then
          Some { group with objects = Names.update parent.name add_to group.objects }
        else Some { group with abstract = add_to group.abstract })
      set

(* -- What meets in it ---------------------------------------------------------------------- *)

let parts { abstract; objects } =
  Option.to_list abstract @ List.map snd (Names.bindings objects)

let rec check_set t set =
  Names.iter
    (fun key group ->
      List.iter (fun part -> check_set t part.below) (parts group);
      Option.iter
        (fun abstract -> Names.iter (fun _ part -> check_parts t key abstract part) group.objects)
        group.abstract)
    set

and check_parts t key one other =
  check_same t key one other;
  Names.iter
    (fun key group ->
      Option.iter (check_groups t key group) (Names.find_opt key other.below))
    one.below

and check_groups t key one other =
  let check = check_parts t key in
  Option.iter (fun abstract -> List.iter (check abstract) (parts other)) one.abstract;
  Names.iter
    (fun name part ->
      Option.iter (check part) other.abstract;
      Option.iter (check part) (Names.find_opt name other.objects))
    one.objects

let check shape root selections =
  let t = { shape; comparisons = Budget.create max_comparisons too_many } in
  check_set t (List.fold_left (add t root) Names.empty selections)
