(** What can be wrong with a value. {!Schema.Error} says what each means. *)

type constant = [ `Bool of bool | `Int of int | `String of string ]
type number = [ `Float of float | `Int of int ]
type json_type = String | Integer | Number | Boolean | Array | Object

type code =
  | Required
  | Repeated_field
  | Unknown_field
  | Wrong_type of json_type
  | Not_a_file
  | Not_utf_8
  | Too_short of { min_length : int }
  | Too_long of { max_length : int }
  | Wrong_pattern of { pattern : string }
  | Wrong_format of Text_format.t
  | Too_small of { minimum : number; exclusive : bool }
  | Too_large of { maximum : number; exclusive : bool }
  | Not_multiple_of of number
  | Too_few_items of { min_items : int }
  | Too_many_items of { max_items : int }
  | Duplicate_item
  | Not_in_enum of string list
  | Not_constant of constant
  | No_match
  | Refused of string
  | Not_json of Json.error
  | More_errors of { omitted : int }

type t = { path : string list; code : code }

(** {1 In words} *)

let article_and_type = function
  | String -> "a string"
  | Integer -> "a whole number"
  | Number -> "a number"
  | Boolean -> "true or false"
  | Array -> "a list"
  | Object -> "an object"

let article_and_format : Text_format.t -> string = function
  | `Email -> "an email address"
  | `Uuid -> "a UUID"
  | `Http_url -> "an http or https URL"
  | `Date -> "a date such as 2024-12-25"
  | `Date_time -> "a date and time with an offset, such as 2024-12-25T10:30:00Z"

(* With the fewest digits that give the same number back, so that 0.07 is not
   0.07000000000000001. *)
let float_text n =
  let digits count = Printf.sprintf "%.*g" count n in
  let is_exact text = float_of_string text = n in
  Option.value (List.find_opt is_exact [ digits 15; digits 16 ]) ~default:(digits 17)

let number_text = function `Int n -> string_of_int n | `Float n -> float_text n
let constant_text constant = Yojson.Safe.to_string (constant : constant :> Yojson.Safe.t)

let message { code; path = _ } =
  let must format = Printf.sprintf ("must " ^^ format) in
  match code with
  | Required -> "is required"
  | Repeated_field -> "is there more than once"
  | Unknown_field -> "is not a known field"
  | Wrong_type json_type -> must "be %s" (article_and_type json_type)
  | Not_a_file -> must "be a file"
  | Not_utf_8 -> must "be UTF-8 text"
  | Too_short { min_length } -> must "be at least %d characters" min_length
  | Too_long { max_length } -> must "be at most %d characters" max_length
  | Wrong_pattern { pattern } -> must "match the pattern %s" pattern
  | Wrong_format format -> must "be %s" (article_and_format format)
  | Too_small { minimum; exclusive = false } -> must "be at least %s" (number_text minimum)
  | Too_small { minimum; exclusive = true } -> must "be greater than %s" (number_text minimum)
  | Too_large { maximum; exclusive = false } -> must "be at most %s" (number_text maximum)
  | Too_large { maximum; exclusive = true } -> must "be less than %s" (number_text maximum)
  | Not_multiple_of step -> must "be a multiple of %s" (number_text step)
  | Too_few_items { min_items } -> must "have at least %d items" min_items
  | Too_many_items { max_items } -> must "have at most %d items" max_items
  | Duplicate_item -> "is in the list already"
  | Not_in_enum names -> must "be one of: %s" (String.concat ", " names)
  | Not_constant constant -> must "be %s" (constant_text constant)
  | No_match -> "matches none of the allowed forms"
  | Refused message -> message
  | Not_json error -> must "be JSON: %s" (Json.error_message error)
  | More_errors { omitted } -> Printf.sprintf "%d more errors are not listed" omitted

let summary errors =
  let in_words error =
    let subject = match error.path with [] -> "the input" | path -> String.concat "." path in
    subject ^ " " ^ message error
  in
  match errors with
  | [] -> ""
  | [ error ] -> in_words error
  | error :: _ :: _ -> in_words error ^ " (and more)"

(** {1 As JSON} *)

let name_of = function
  | Required -> "required_field"
  | Repeated_field -> "repeated_field"
  | Unknown_field -> "unknown_field"
  | Wrong_type _ -> "type_error"
  | Not_a_file -> "not_a_file"
  | Not_utf_8 -> "invalid_utf8"
  | Too_short _ -> "string_too_short"
  | Too_long _ -> "string_too_long"
  | Wrong_pattern _ -> "pattern_mismatch"
  | Wrong_format _ -> "format_invalid"
  | Too_small _ -> "number_too_small"
  | Too_large _ -> "number_too_large"
  | Not_multiple_of _ -> "not_multiple_of"
  | Too_few_items _ -> "array_too_short"
  | Too_many_items _ -> "array_too_long"
  | Duplicate_item -> "duplicate_item"
  | Not_in_enum _ -> "invalid_enum"
  | Not_constant _ -> "const_mismatch"
  | No_match -> "any_of_none"
  | Refused _ -> "custom_validation"
  | Not_json _ -> "parse_error"
  | More_errors _ -> "more_errors"

let entry ~path ~name text : Yojson.Safe.t =
  `Assoc
    [ ("path", `String (match path with [] -> "root" | path -> String.concat "." path));
      ("message", `String text);
      ("code", `String name) ]

let to_json errors : Yojson.Safe.t =
  let entry_of error = entry ~path:error.path ~name:(name_of error.code) (message error) in
  `List (List.map entry_of errors)
