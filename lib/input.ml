(** Reading a request with a {!Schema}. *)

type error =
  | Invalid of Schema.error list
  | Bad_form of Urlencoded.error

let invalid errors = Invalid errors

let json schema req =
  match Request.json_body req with
  | Error error -> Error (Invalid [ { path = []; code = Not_json error } ])
  | Ok json -> Result.map_error invalid (Schema.decode schema json)

let pairs fields = function
  | Error error -> Error (Bad_form error)
  | Ok pairs -> Result.map_error invalid (Schema.decode_pairs fields pairs)

let query fields req = pairs fields (Request.query_fields req)
let form fields req = pairs fields (Request.form_body req)

let status = function
  | Invalid _ -> `Bad_request
  | Bad_form (Too_many_fields _) -> `Request_entity_too_large

let to_json = function
  | Invalid errors -> Schema.errors_to_json errors
  | Bad_form (Too_many_fields _ as error) ->
    Schema_error.entries_to_json
      [ { path = []; name = "too_many_fields"; text = Urlencoded.error_message error } ]

let response error = Response.json ~status:(status error) (to_json error)
