(** What a handler accepts, declared once. *)

include Schema_type
module Error = Schema_error

type constant = Schema_error.constant
type format = Text_format.t

let default_max_errors = 100
let decode ?(max_errors = default_max_errors) schema json = Schema_decode.json ~max_errors schema json

let decode_pairs ?(max_errors = default_max_errors) ?(files = []) fields pairs =
  Schema_decode.pairs ~max_errors ~files fields pairs

let json_schema = Schema_json.json_schema

module Private = struct
  include Schema_parts

  type definitions = Schema_json.definitions

  let definitions = Schema_json.definitions
  let used_by = Schema_json.used_by
  let describe = Schema_json.describe
  let defined = Schema_json.defined
end
