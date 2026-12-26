(** What the errors of a schema look like outside. *)

open Schema_type

let code_name = function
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

let article_and_type = function
  | String -> "a string"
  | Integer -> "a whole number"
  | Number -> "a number"
  | Boolean -> "true or false"
  | Array -> "a list"
  | Object -> "an object"

let article_and_format : Text_format.t -> string = function
  | Email -> "an email address"
  | Uuid -> "a UUID"
  | Http_url -> "an http or https URL"
  | Date -> "a date such as 2024-12-25"
  | Date_time -> "a date and time with an offset, such as 2024-12-25T10:30:00Z"

let printed (value : [< number | constant ]) = Yojson.Safe.to_string (value :> Yojson.Safe.t)

let message code =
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
  | Too_small { minimum; exclusive = false } -> must "be at least %s" (printed minimum)
  | Too_small { minimum; exclusive = true } -> must "be greater than %s" (printed minimum)
  | Too_large { maximum; exclusive = false } -> must "be at most %s" (printed maximum)
  | Too_large { maximum; exclusive = true } -> must "be less than %s" (printed maximum)
  | Not_multiple_of step -> must "be a multiple of %s" (printed step)
  | Too_few_items { min_items } -> must "have at least %d items" min_items
  | Too_many_items { max_items } -> must "have at most %d items" max_items
  | Duplicate_item -> "is in the list already"
  | Not_in_enum names -> must "be one of: %s" (String.concat ", " names)
  | Not_constant constant -> must "be %s" (printed constant)
  | No_match -> "matches none of the allowed forms"
  | Refused message -> message
  | Not_json error -> must "be JSON: %s" (Json.error_message error)
  | More_errors { omitted } -> Printf.sprintf "%d more errors are not listed" omitted

type entry = { path : string list; name : string; text : string }

let entries_to_json entries =
  let one { path; name; text } =
    `Assoc
      [ ("path", `String (match path with [] -> "root" | path -> String.concat "." path));
        ("message", `String text);
        ("code", `String name) ]
  in
  `Assoc [ ("errors", `List (List.map one entries)) ]

let to_json errors =
  entries_to_json
    (List.map (fun ({ path; code } : error) -> { path; name = code_name code; text = message code }) errors)
