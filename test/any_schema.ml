(** Schemas that nobody has chosen, and values that fit most of them more or less, for
    [test_api_qcheck.ml]. *)

module Schema = Kirin.Schema
module Gen = QCheck2.Gen

type json = Yojson.Safe.t

(** {1 Declarations} *)

type need = Required | With_default | Optional

(** What a schema is made of, for a generator of its values. *)
type shape =
  | Text of { min_length : int option; max_length : int option; pattern : string option }
  | Int of { minimum : int option; maximum : int option; multiple_of : int option }
  | Float of { minimum : float option; exclusive_maximum : float option }
  | Bool
  | Enum of string list
  | Const of Schema.constant
  | Json
  | List of { min_items : int option; max_items : int option; unique_items : bool; item : shape }
  | Nullable of shape
  | Object of { additional : bool; members : member list }
  | Tagged of (string * member list) list
  | Any_of of shape list
  | Named of shape
  | Tree of shape  (** A value, and trees below it. *)

and member = { name : string; need : need; shape : shape }

let tag = "kind"

(** No two schemas of one document may have the same name. *)
let fresh_names () =
  let count = ref 0 in
  fun () ->
    incr count;
    Printf.sprintf "Schema.%d" !count

(* What becomes of a value does not matter here, so that all schemas have one type. *)
let ignoring schema = Schema.map (fun _ -> Ok ()) schema

let rec schema_of fresh shape : unit Schema.t =
  match shape with
  | Text { min_length; max_length; pattern } ->
    ignoring (Schema.string ?min_length ?max_length ?pattern ())
  | Int { minimum; maximum; multiple_of } -> ignoring (Schema.int ?minimum ?maximum ?multiple_of ())
  | Float { minimum; exclusive_maximum } -> ignoring (Schema.float ?minimum ?exclusive_maximum ())
  | Bool -> ignoring Schema.bool
  | Enum names -> Schema.enum (List.map (fun name -> (name, ())) names)
  | Const constant -> Schema.const constant
  | Json -> ignoring Schema.json
  | List { min_items; max_items; unique_items; item } ->
    ignoring (Schema.list ?min_items ?max_items ~unique_items (schema_of fresh item))
  | Nullable shape -> ignoring (Schema.nullable (schema_of fresh shape))
  | Object { additional; members } -> Schema.obj ~additional (fields_of fresh members)
  | Tagged cases ->
    Schema.tagged tag (List.map (fun (name, members) -> (name, fields_of fresh members)) cases)
  | Any_of shapes -> Schema.any_of (List.map (schema_of fresh) shapes)
  | Named shape -> Schema.named (fresh ()) (schema_of fresh shape)
  | Tree shape ->
    let value = schema_of fresh shape in
    Schema.recursive (fresh ()) (fun tree ->
      Schema.(
        obj
          (let+ () = field "value" value
           and+ _ = field ~default:[] "children" (list tree) in
           ())))

and fields_of fresh members : unit Schema.fields =
  let add before { name; need; shape } =
    let schema = schema_of fresh shape in
    let this =
      match need with
      | Required -> Schema.field name schema
      | With_default -> Schema.field ~default:() name schema
      | Optional -> Schema.(let+ _ = optional_field name schema in ())
    in
    Schema.(
      let+ () = before
      and+ () = this in
      ())
  in
  List.fold_left add (Schema.return ()) members

(** {1 Choosing one} *)

let one_of values = Gen.oneof (List.map Gen.pure values)

let rec all = function
  | [] -> Gen.pure []
  | gen :: others -> Gen.map2 List.cons gen (all others)

(* Most values should be right, so there are not many limits. *)
let sometimes gen = Gen.option ~ratio:0.4 gen

(* Two limits with something between them. *)
let limits lowest highest =
  let open Gen in
  let* low = sometimes (int_range lowest highest) in
  let+ room = sometimes (int_range 0 3) in
  (low, Option.map (( + ) (Option.value low ~default:0)) room)

(** A value without parts. *)
let simple =
  let open Gen in
  let text =
    let* min_length, max_length = limits 0 2 in
    let+ pattern = sometimes (one_of (List.map fst Json_schema.patterns)) in
    Text { min_length; max_length; pattern }
  and int =
    let* minimum, maximum = limits (-2) 3 in
    let+ multiple_of = sometimes (int_range 2 3) in
    Int { minimum; maximum; multiple_of }
  and float =
    let+ minimum = sometimes (map Float.of_int (int_range (-2) 2))
    and+ exclusive_maximum = sometimes (map Float.of_int (int_range 3 5)) in
    Float { minimum; exclusive_maximum }
  and enum = map (fun names -> Enum names) (one_of [ [ "a" ]; [ "a"; "ab" ]; [ "7"; "가나" ] ])
  and const = map (fun constant -> Const constant) (one_of [ `String "a"; `Int 2; `Bool true ]) in
  oneof [ text; int; float; pure Bool; enum; const ]

let list_of item =
  let open Gen in
  let* min_items, max_items = limits 0 2 in
  let+ unique_items = bool
  and+ item = item in
  List { min_items; max_items; unique_items; item }

let members_of shape =
  let open Gen in
  let member name =
    let+ need = one_of [ Required; With_default; Optional ]
    and+ shape = shape in
    { name; need; shape }
  in
  let* names = one_of [ []; [ "a" ]; [ "a"; "b" ]; [ "a"; "b"; "c" ] ] in
  all (List.map member names)

(** Everything that JSON can have, in so many levels. *)
let rec shape depth =
  if depth = 0 then simple
  else
    let open Gen in
    let inner = shape (depth - 1) in
    let obj =
      let+ additional = bool
      and+ members = members_of inner in
      Object { additional; members }
    and tagged =
      let+ one = members_of inner
      and+ other = members_of inner in
      Tagged [ ("one", one); ("other", other) ]
    in
    oneof
      [
        simple;
        pure Json;
        list_of inner;
        obj;
        tagged;
        map2 (fun one other -> Any_of [ one; other ]) inner inner;
        map (fun shape -> Nullable shape) inner;
        map (fun shape -> Named shape) inner;
        map (fun shape -> Tree shape) inner;
      ]

(** {1 Values} *)

(* Of every kind, to stand where another one is asked for. *)
let anything : json list =
  [
    `Null; `Bool true; `Int 2; `Float 2.; `Float 2.5; `String "a"; `String "7"; `List [];
    `List [ `Int 3; `Float 3. ]; `Assoc []; `Assoc [ ("a", `String "a"); ("b", `Int 7) ];
  ]

(** Mostly of the kind that the shape asks for, whatever its limits are. *)
let rec value shape : json Gen.t =
  let open Gen in
  let of_its_kind =
    match shape with
    | Text _ -> map (fun text -> `String text) (one_of [ "a"; "ab"; "abb"; "가나"; "7"; "" ])
    | Int _ -> oneof [ map (fun n -> `Int n) (int_range (-3) 7); one_of [ `Float 2.; `Float 2.5 ] ]
    | Float _ -> one_of [ `Int 2; `Int 3; `Int 4; `Float (-2.5); `Float 1.5; `Float 2. ]
    | Bool -> map (fun value -> `Bool value) bool
    | Enum names -> map (fun name -> `String name) (one_of names)
    | Const constant -> pure (constant :> json)
    | Json -> one_of anything
    | List { item; _ } -> map (fun items -> `List items) (list_size (int_range 0 3) (value item))
    | Nullable shape -> oneof [ pure `Null; value shape; value shape ]
    | Object { members; _ } -> map (fun members -> `Assoc members) (values members)
    | Tagged cases ->
      let* name, members = one_of cases in
      map (fun members -> `Assoc ((tag, `String name) :: members)) (values members)
    | Any_of shapes -> oneof (List.map value shapes)
    | Named shape -> value shape
    | Tree shape ->
      let rec tree depth =
        let below = if depth = 0 then pure [] else list_size (int_range 0 2) (tree (depth - 1)) in
        map2
          (fun value children -> `Assoc [ ("value", value); ("children", `List children) ])
          (value shape) below
      in
      tree 2
  in
  oneof (one_of anything :: List.init 15 (fun _ -> of_its_kind))

(* Sometimes one is missing, and sometimes there is one that nobody has declared. *)
and values members =
  let open Gen in
  let one { name; need; shape } =
    let* is_there =
      match need with
      | Required -> map (fun n -> n > 0) (int_range 0 9)
      | With_default | Optional -> bool
    in
    if is_there then map (fun value -> [ (name, value) ]) (value shape) else pure []
  in
  let+ members = all (List.map one members)
  and+ others = one_of [ []; []; []; []; [ ("other", `Int 7) ] ] in
  List.concat members @ others
