(** As much of JSON Schema 2020-12 as an OpenAPI document of Kirin has. This is written after
    the standard and not after {!Kirin.Schema}. So a test can ask both about a value, and has
    two answers to compare. *)

type json = Yojson.Safe.t

(** {1 Finding something in a document} *)

let find name (value : json) =
  match value with
  | `Assoc members -> List.assoc_opt name members
  | `List items -> Option.bind (int_of_string_opt name) (List.nth_opt items)
  | `Null | `Bool _ | `Int _ | `Intlit _ | `Float _ | `String _ -> None

(** What is at the end of a path, such as [["paths"; "/users"; "get"; "parameters"; "0"]]. *)
let at path document =
  let step value name =
    match find name value with
    | Some value -> value
    | None -> failwith (Printf.sprintf "there is no %S in %s" name (Yojson.Safe.to_string value))
  in
  List.fold_left step document path

let resolve document reference =
  match String.split_on_char '/' reference with
  | "#" :: path -> at path document
  | _ -> failwith (reference ^ " is not in the document")

(** What a [$ref] stands for, and everything else as it is. *)
let rec resolved document value =
  match find "$ref" value with
  | Some (`String reference) -> resolved document (resolve document reference)
  | Some _ | None -> value

(** What the schema of an object says about its members: the name of each, whether it has to
    be there, and its schema. *)
let properties schema =
  let required =
    match find "required" schema with Some (`List names) -> names | Some _ | None -> []
  in
  match find "properties" schema with
  | Some (`Assoc properties) ->
    List.map (fun (name, schema) -> (name, List.mem (`String name) required, schema)) properties
  | Some _ | None -> []

(** All members of all objects, however deep. *)
let rec members (value : json) =
  match value with
  | `Assoc list -> list @ List.concat_map (fun (_, value) -> members value) list
  | `List items -> List.concat_map members items
  | `Null | `Bool _ | `Int _ | `Intlit _ | `Float _ | `String _ -> []

(** {1 Asking whether a value is valid} *)

(** The patterns that the tests use, with what they mean, instead of a second engine for
    regular expressions. *)
let patterns =
  [
    ("^a", String.starts_with ~prefix:"a");
    ("b$", String.ends_with ~suffix:"b");
    ("^[0-9]+$", fun text -> text <> "" && String.for_all (fun c -> '0' <= c && c <= '9') text);
  ]

let number : json -> float option = function
  | `Int n -> Some (Float.of_int n)
  | `Intlit digits -> float_of_string_opt digits
  | `Float n -> Some n
  | `Null | `Bool _ | `String _ | `List _ | `Assoc _ -> None

(* 1 and 1.0 are the same, and the members of an object have no order. *)
let rec same (one : json) (other : json) =
  match one, other with
  | `Assoc one, `Assoc other ->
    List.compare_lengths one other = 0
    && List.for_all
         (fun (name, value) -> Option.fold ~none:false ~some:(same value) (List.assoc_opt name other))
         one
  | `List one, `List other -> List.compare_lengths one other = 0 && List.for_all2 same one other
  | _, _ ->
    (match number one, number other with
     | Some one, Some other -> Float.equal one other
     | Some _, None | None, (Some _ | None) -> one = other)

let rec all_distinct = function
  | [] -> true
  | item :: others -> (not (List.exists (same item) others)) && all_distinct others

(* Each code point of UTF-8 has one byte that is not 10xxxxxx. *)
let characters text =
  String.fold_left (fun count c -> if Char.code c land 0xC0 = 0x80 then count else count + 1) 0 text

let has_type name (value : json) =
  match name, value with
  | "null", `Null
  | "boolean", `Bool _
  | "string", `String _
  | "array", `List _
  | "object", `Assoc _
  | ("number" | "integer"), (`Int _ | `Intlit _) ->
    true
  | "number", `Float _ -> true
  | "integer", `Float n -> Float.is_integer n
  | ("null" | "boolean" | "string" | "array" | "object" | "number" | "integer"), _ -> false
  | _ -> failwith (name ^ " is no type")

let is_within keyword limit n =
  match keyword with
  | `Minimum -> n >= limit
  | `Maximum -> n <= limit
  | `Exclusive_minimum -> n > limit
  | `Exclusive_maximum -> n < limit
  | `Multiple_of -> Float.is_integer (n /. limit)

(** [is_valid document schema value], where the references of [schema] are for [document].
    A keyword that is not known here is a failure, so that none is forgotten. *)
let rec is_valid document (schema : json) value =
  match schema with
  | `Assoc keywords ->
    List.for_all (fun (keyword, rule) -> holds document keywords keyword rule value) keywords
  | _ -> failwith ("no schema: " ^ Yojson.Safe.to_string schema)

(* A rule for another type than that of the value says nothing about it. *)
and holds document keywords keyword (rule : json) (value : json) =
  let is_valid = is_valid document in
  let text rule = match value with `String text -> rule text | _ -> true in
  let items rule = match value with `List items -> rule items | _ -> true in
  let members rule = match value with `Assoc members -> rule members | _ -> true in
  let within keyword =
    match number rule, number value with
    | Some limit, Some n -> is_within keyword limit n
    | Some _, None -> true
    | None, _ -> failwith "a limit is a number"
  in
  match keyword, rule with
  | ("description" | "contentMediaType"), `String _ -> true
  | "$ref", `String reference -> is_valid (resolve document reference) value
  | "type", `String name -> has_type name value
  | "const", _ -> same rule value
  | "enum", `List allowed -> List.exists (same value) allowed
  | "anyOf", `List schemas -> List.exists (fun schema -> is_valid schema value) schemas
  | "oneOf", `List schemas ->
    List.length (List.filter (fun schema -> is_valid schema value) schemas) = 1
  | "minLength", `Int limit -> text (fun text -> characters text >= limit)
  | "maxLength", `Int limit -> text (fun text -> characters text <= limit)
  | "pattern", `String pattern -> text (List.assoc pattern patterns)
  | "minimum", _ -> within `Minimum
  | "maximum", _ -> within `Maximum
  | "exclusiveMinimum", _ -> within `Exclusive_minimum
  | "exclusiveMaximum", _ -> within `Exclusive_maximum
  | "multipleOf", _ -> within `Multiple_of
  | "items", _ -> items (List.for_all (is_valid rule))
  | "minItems", `Int limit -> items (fun items -> List.length items >= limit)
  | "maxItems", `Int limit -> items (fun items -> List.length items <= limit)
  | "uniqueItems", `Bool distinct -> items (fun items -> (not distinct) || all_distinct items)
  | "properties", `Assoc properties ->
    members
      (List.for_all (fun (name, value) ->
         match List.assoc_opt name properties with
         | Some schema -> is_valid schema value
         | None -> true))
  | "required", `List names ->
    members (fun members ->
      List.for_all
        (function `String name -> List.mem_assoc name members | _ -> failwith "a name is a text")
        names)
  | "additionalProperties", `Bool false ->
    let declared =
      match List.assoc_opt "properties" keywords with
      | Some (`Assoc properties) -> List.map fst properties
      | Some _ | None -> []
    in
    members (List.for_all (fun (name, _) -> List.mem name declared))
  | _, _ -> failwith (Printf.sprintf "what is %S?" keyword)
