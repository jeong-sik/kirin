(** Reading a value with a schema. *)

open Schema_error
open Schema_type

let ( let* ) = Option.bind

(** {1 Input} *)

type single = Value of Yojson.Safe.t | Text of string | Upload of Multipart.file

type input =
  | One of single
  | Entries of single list  (** Everything that a form has for one name, at least one. *)
  | Repeated  (** A name that a JSON object has more than once. *)

(* The members of a JSON object that [names] has. *)
let of_members names members =
  List.fold_left
    (fun found (name, value) ->
      if Name_set.mem name names then
        Names.update name (function None -> Some (One (Value value)) | Some _ -> Some Repeated) found
      else found)
    Names.empty members

(* The fields of a form that [names] has. *)
let of_form names pairs files =
  let add entry (name, value) found =
    if Name_set.mem name names then Names.add_to_list name (entry value) found else found
  in
  List.fold_right (add (fun file -> Upload file)) files Names.empty
  |> List.fold_right (add (fun text -> Text text)) pairs
  |> Names.map (fun entries -> Entries entries)

(** {1 Values without parts} *)

let text_of = function
  | Value (`String text) | Text text -> if String.is_valid_utf_8 text then Ok text else Error Not_utf_8
  | Value _ | Upload _ -> Error (Wrong_type String)

let whole_number = Pattern.compile "^-?[0-9]+$"
let decimal_number = Pattern.compile "^-?(?:[0-9]+(?:\\.[0-9]+)?|\\.[0-9]+)(?:[eE][+-]?[0-9]+)?$"

let does_not_fit ~negative =
  if negative then Error (Too_small { minimum = `Int min_int; exclusive = false })
  else Error (Too_large { maximum = `Int max_int; exclusive = false })

let int_of_digits digits =
  match int_of_string_opt digits with
  | Some n -> Ok n
  | None -> does_not_fit ~negative:(String.starts_with ~prefix:"-" digits)

(* [min_int] is a power of two, so it is exact as a [float]. *)
let fits_in_int n = Float.of_int min_int <= n && n < -.Float.of_int min_int

let int_of = function
  | Value (`Int n) -> Ok n
  | Value (`Intlit digits) -> int_of_digits digits
  | Value (`Float n) when Float.is_integer n ->
    if fits_in_int n then Ok (Float.to_int n) else does_not_fit ~negative:(n < 0.)
  | Text text when Pattern.matches whole_number text -> int_of_digits text
  | Value _ | Text _ | Upload _ -> Error (Wrong_type Integer)

let float_of single =
  let number =
    match single with
    | Value (`Float n) -> Some n
    | Value (`Int n) -> Some (Float.of_int n)
    | Value (`Intlit text) -> float_of_string_opt text
    | Text text when Pattern.matches decimal_number text -> float_of_string_opt text
    | Value _ | Text _ | Upload _ -> None
  in
  match number with
  | Some n when Float.is_finite n -> Ok n
  | Some _ | None -> Error (Wrong_type Number)

(* The words that forms and query strings use. ["on"] is what a browser sends
   for a ticked checkbox. *)
let bool_of_word word =
  match String.lowercase_ascii word with
  | "true" | "1" | "yes" | "on" -> Some true
  | "false" | "0" | "no" | "off" -> Some false
  | _ -> None

let bool_of single =
  let value =
    match single with Value (`Bool b) -> Some b | Text word -> bool_of_word word | Value _ | Upload _ -> None
  in
  Option.to_result ~none:(Wrong_type Boolean) value

(* A field of a form that is not a simple value is JSON text. A script that says
   that it is JSON, with a [Blob], sends it as a file. *)
let json_of = function
  | Value value -> Ok value
  | Text text | Upload { content = text; _ } ->
    Result.map_error (fun error -> Not_json error) (Json.parse text)

let file_of = function Upload file -> Ok file | Value _ | Text _ -> Error Not_a_file

let is_constant (constant : constant) single =
  match constant with
  | `String expected -> text_of single = Ok expected
  | `Int expected -> int_of single = Ok expected
  | `Bool expected -> bool_of single = Ok expected

(** {1 Where the decoder is} *)

type step = Name of string | Index of int

module Steps = Map.Make (struct
  type t = step

  let compare one other =
    match one, other with
    | Name one, Name other -> String.compare one other
    | Index one, Index other -> Int.compare one other
    | Name _, Index _ -> -1
    | Index _, Name _ -> 1
end)

(* The errors so far, the last one first, and how many more may be listed. *)
type log = { mutable errors : Schema_error.t list; mutable room : int; mutable omitted : int }

type result_of_recursive = Result_of : 'a Type.Id.t * 'a option -> result_of_recursive

(* One for each value below a union. *)
type seen = { mutable below : seen Steps.t; mutable results : result_of_recursive list }

(* The branches of a union are asked one after the other whether they match.
   Then only the answer counts, not the errors. What a recursive schema made of
   a value is kept in [seen], so the next branch that needs it does not read the
   value again. Without that, each level of nesting would multiply the work by
   the number of branches. A union without a recursive schema in it keeps
   nothing: what it multiplies the work by is as large as its declaration. *)
type mode =
  | Report of step list * log  (** The steps to the value, the last one first. *)
  | Decide of seen option

let nothing_seen () = { below = Steps.empty; results = [] }

let enter step mode =
  match mode with
  | Report (steps, log) -> Report (step :: steps, log)
  | Decide None -> mode
  | Decide (Some seen) ->
    (match Steps.find_opt step seen.below with
     | Some below -> Decide (Some below)
     | None ->
       let below = nothing_seen () in
       seen.below <- Steps.add step below seen.below;
       Decide (Some below))

let path steps =
  List.rev_map (function Name name -> name | Index index -> string_of_int index) steps

let report mode code =
  match mode with
  | Decide _ -> ()
  | Report (_, log) when log.room <= 0 -> log.omitted <- log.omitted + 1
  | Report (steps, log) ->
    log.room <- log.room - 1;
    log.errors <- { path = path steps; code } :: log.errors

let fail mode code =
  report mode code;
  None

(* Errors are for the client. A branch that does not match needs one reason. *)
let goes_on_after_error = function Report _ -> true | Decide _ -> false

let rec result_of : type a. a Type.Id.t -> result_of_recursive list -> a option option =
 fun id results ->
  match results with
  | [] -> None
  | Result_of (other, result) :: rest ->
    (match Type.Id.provably_equal other id with
     | Some Type.Equal -> Some result
     | None -> result_of id rest)

(** {1 Decoding} *)

let check mode rules value =
  let rec all_hold so_far = function
    | [] -> so_far
    | rule :: rest when rule.holds value -> all_hold so_far rest
    | rule :: rest ->
      report mode rule.broken;
      if rule.stops then false else all_hold false rest
  in
  if all_hold true rules then Some value else None

let single mode read input =
  let one =
    match input with
    | One single | Entries [ single ] -> Ok single
    | Entries _ | Repeated -> Error Repeated_field
  in
  match Result.bind one read with Ok value -> Some value | Error code -> fail mode code

let members mode input =
  let* json = single mode json_of input in
  match json with `Assoc members -> Some members | _ -> fail mode (Wrong_type Object)

let items mode input =
  match input with
  | Entries entries -> Some entries
  | One _ | Repeated ->
    let* json = single mode json_of input in
    (match json with
     | `List values -> Some (List.map (fun value -> Value value) values)
     | _ -> fail mode (Wrong_type Array))

(* JSON does not tell [1] from [1.0], nor objects by the order of their names. *)
let rec canonical : Yojson.Safe.t -> Yojson.Safe.t = function
  | `Int n when Float.to_int (Float.of_int n) = n -> `Float (Float.of_int n)
  | `List values -> `List (List.map canonical values)
  | `Assoc members ->
    let by_name (one, _) (other, _) = String.compare one other in
    `Assoc (List.stable_sort by_name (List.map (fun (name, value) -> (name, canonical value)) members))
  | value -> value

module Items = Set.Make (struct
  type t = single

  let compare = Stdlib.compare
end)

let all_distinct mode items =
  let _, distinct, _ =
    List.fold_left
      (fun (index, distinct, before) item ->
        if Items.mem item before then begin
          report (enter (Index index) mode) Duplicate_item;
          (index + 1, false, before)
        end
        else (index + 1, distinct, Items.add item before))
      (0, true, Items.empty) items
  in
  distinct

let only_known mode names members =
  List.fold_left
    (fun known (name, _) ->
      if Name_set.mem name names then known
      else begin
        report (enter (Name name) mode) Unknown_field;
        false
      end)
    true members

let as_text = function
  | Upload { content_type = Some content_type; content; filename = _ }
    when String.equal (Header_value.main content_type) Schema_parts.plain_type ->
    Text content
  | single -> single

(* What was sent for a field. A script can say that a part of a form is a text only
   with a [Blob], and a part that is one has the name of a file. So it is a text where
   the schema has no place for a file. *)
let sent name schema found =
  let is_upload = function Upload _ -> true | Text _ | Value _ -> false in
  match Names.find_opt name found with
  | Some (Entries entries) when List.exists is_upload entries && not (Schema_parts.has_file schema) ->
    Some (Entries (List.map as_text entries))
  | sent -> sent

(* The same for a field that may be missing. A browser sends an empty text for an
   input that nobody filled in. That is the [null] of a schema that has one, and
   nothing for any other. *)
let filled_in name schema found =
  match sent name schema found with
  | Some (Entries [ Text "" ]) when not (Schema_parts.has_null schema) -> None
  | sent -> sent

let rec read : type a. mode -> a t -> input -> a option =
 fun mode schema input ->
  match schema with
  | Text rules ->
    let* value = single mode text_of input in
    check mode rules value
  | Int rules ->
    let* value = single mode int_of input in
    check mode rules value
  | Float rules ->
    let* value = single mode float_of input in
    check mode rules value
  | Bool -> single mode bool_of input
  | Enum { allowed; by_name } ->
    let* name = single mode text_of input in
    (match Names.find_opt name by_name with
     | Some _ as value -> value
     | None -> fail mode (Not_in_enum allowed))
  | Constant constant ->
    let* single = single mode Result.ok input in
    if is_constant constant single then Some () else fail mode (Not_constant constant)
  | Raw -> single mode json_of input
  | File -> single mode file_of input
  | List { counts; distinct; item } ->
    let* items = items mode input in
    let count = check mode counts (List.length items) in
    let distinct = (not distinct) || all_distinct mode (List.map (json_value item) items) in
    let* values = read_items mode item items in
    if Option.is_some count && distinct then Some values else None
  | Nullable schema ->
    (match input with
     | One (Value `Null | Text "") | Entries [ Text "" ] -> Some None
     | One _ | Entries _ | Repeated -> Option.map Option.some (read mode schema input))
  | Record { fields = { names; shape }; additional } ->
    let* members = members mode input in
    let value = read_fields mode shape (of_members names members) in
    if additional || only_known mode names members then value else None
  | Tagged { tag; cases } ->
    let* members = members mode input in
    let case = Field { name = tag; schema = Enum cases; default = None; description = None } in
    let* { names; shape } = read_fields mode case (of_members (Name_set.singleton tag) members) in
    read_fields mode shape (of_members names members)
  | Any_of { schemas; recursive } ->
    let seen =
      match mode with
      | Decide (Some _ as seen) -> seen
      | Decide None | Report _ -> if recursive then Some (nothing_seen ()) else None
    in
    (match List.find_map (fun schema -> read (Decide seen) schema input) schemas with
     | Some _ as value -> value
     | None -> fail mode No_match)
  | Map (check, schema) ->
    let* value = read mode schema input in
    (match check value with Ok value -> Some value | Error message -> fail mode (Refused message))
  | Recursive node ->
    (match mode with
     | Report _ | Decide None -> read mode (body_of node) input
     | Decide (Some seen) ->
       (match result_of node.id seen.results with
        | Some result -> result
        | None ->
          let result = read mode (body_of node) input in
          seen.results <- Result_of (node.id, result) :: seen.results;
          result))

(* An item as the JSON value that its schema reads, to compare it with the others: [2] and
   [02] in a form are the same number. A text that the schema cannot read stays a text. *)
and json_value : type a. a t -> single -> single =
 fun schema item ->
  match item with
  | Value value -> Value (canonical value)
  | Text _ | Upload _ ->
    let read_by reader to_json =
      match reader item with Ok value -> Value (canonical (to_json value)) | Error _ -> item
    in
    (match schema with
     | Text _ | Enum _ | File -> item
     | Int _ -> read_by int_of int_json
     | Float _ -> read_by float_of float_json
     | Bool -> read_by bool_of (fun value -> `Bool value)
     | Constant constant ->
       if is_constant constant item then Value (canonical (constant :> Yojson.Safe.t)) else item
     | Raw | List _ | Record _ | Tagged _ -> read_by json_of Fun.id
     | Nullable schema -> json_value schema item
     | Map (_, schema) -> json_value schema item
     | Recursive node -> json_value (body_of node) item
     | Any_of { schemas; _ } ->
       let reads schema = Option.is_some (read (Decide None) schema (One item)) in
       Option.fold ~none:item ~some:(fun schema -> json_value schema item) (List.find_opt reads schemas))

and read_items : type a. mode -> a t -> single list -> a list option =
 fun mode schema items ->
  let rec from index values = function
    | [] -> Option.map List.rev values
    | item :: rest ->
      (match read (enter (Index index) mode) schema (One item) with
       | None when not (goes_on_after_error mode) -> None
       | value ->
         let values = match value, values with Some value, Some values -> Some (value :: values) | _, _ -> None in
         from (index + 1) values rest)
  in
  from 0 (Some []) items

and read_fields : type a. mode -> a shape -> input Names.t -> a option =
 fun mode shape found ->
  match shape with
  | Return value -> Some value
  | Field { name; schema; default = None; description = _ } ->
    (match sent name schema found with
     | None -> fail (enter (Name name) mode) Required
     | Some input -> read (enter (Name name) mode) schema input)
  | Field { name; schema; default = Some default; description = _ } ->
    (match filled_in name schema found with
     | None -> Some default
     | Some input -> read (enter (Name name) mode) schema input)
  | Optional { name; schema; description = _ } ->
    (match filled_in name schema found with
     | None -> Some None
     | Some input -> Option.map Option.some (read (enter (Name name) mode) schema input))
  | Both (one, other) ->
    (match read_fields mode one found with
     | None when not (goes_on_after_error mode) -> None
     | one ->
       let other = read_fields mode other found in
       (match one, other with Some one, Some other -> Some (one, other) | None, _ | _, None -> None))
  | Apply (build, shape) -> Option.map build (read_fields mode shape found)

(* A [read] that returns [None] has reported why. *)
let collect ~max_errors read =
  let log = { errors = []; room = max_errors; omitted = 0 } in
  match read (Report ([], log)) with
  | Some value -> Ok value
  | None ->
    let { errors; omitted; room = _ } = log in
    let last = if omitted = 0 then [] else [ { path = []; code = More_errors { omitted } } ] in
    Error (List.rev_append errors last)

let json ~max_errors schema json = collect ~max_errors (fun mode -> read mode schema (One (Value json)))

let pairs ~max_errors ~files { names; shape } pairs =
  collect ~max_errors (fun mode -> read_fields mode shape (of_form names pairs files))
