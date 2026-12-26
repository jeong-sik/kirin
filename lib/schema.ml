(** What a handler accepts, declared once. *)

include Schema_type

type format = Text_format.t = Email | Uuid | Http_url | Date | Date_time

let default_max_errors = 100
let decode ?(max_errors = default_max_errors) schema json = Schema_decode.json ~max_errors schema json

let decode_pairs ?(max_errors = default_max_errors) ?(files = []) fields pairs =
  Schema_decode.pairs ~max_errors ~files fields pairs

let json_schema = Schema_json.json_schema

(** {1 Errors} *)

let message error = Schema_error.message error.code
let errors_to_json = Schema_error.to_json
