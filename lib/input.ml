(** Reading a request with a {!Schema}. *)

type error =
  | Unreadable of Kirin_http.Body.error
  | Invalid of Schema.Error.t list
  | Not_json
  | Not_a_form
  | Bad_form of Urlencoded.error
  | Bad_upload of Multipart.error

let invalid errors = Invalid errors

let body (req : Request.t) =
  Result.map_error (fun error -> Unreadable error) (Kirin_http.Body.to_result req.body)

let json schema req =
  if not (Request.is_json req) then Error Not_json
  else
    Result.bind (body req) (fun text ->
        match Json.parse text with
        | Error error -> Error (Invalid [ { path = []; code = Schema.Error.Not_json error } ])
        | Ok json -> Result.map_error invalid (Schema.decode schema json))

let pairs fields = function
  | Error error -> Error (Bad_form error)
  | Ok pairs -> Result.map_error invalid (Schema.decode_pairs fields pairs)

let query fields req = pairs fields (Request.query_fields req)

let form fields req =
  match Multipart.read req with
  | Ok { fields = texts; files } -> Result.map_error invalid (Schema.decode_pairs ~files fields texts)
  | Error Not_multipart when Request.media_type req = Some "application/x-www-form-urlencoded" ->
    Result.bind (body req) (fun text -> pairs fields (Urlencoded.parse text))
  | Error Not_multipart -> Error Not_a_form
  | Error (Unreadable error) -> Error (Unreadable error)
  | Error error -> Error (Bad_upload error)

let status : error -> Http.Status.t = function
  | Unreadable error -> Kirin_http.Body.error_status error
  | Invalid _ -> `Bad_request
  | Not_json | Not_a_form -> `Unsupported_media_type
  | Bad_form (Too_many_fields _) -> `Request_entity_too_large
  | Bad_upload error -> Multipart.status error

let unreadable_name : Kirin_http.Body.error -> string = function
  | Too_large _ -> "too_large"
  | Cut_short -> "cut_short"
  | Bad_chunk -> "bad_chunk"
  | Timed_out -> "timed_out"

let response error =
  let answer ?detail errors =
    Response.problem (status error) ?detail ~members:[ ("errors", errors) ]
  in
  let one ?(path = []) name text =
    answer ~detail:text (`List [ Schema_error.entry ~path ~name text ])
  in
  let unreadable error =
    one (unreadable_name error) (Format.asprintf "%a" Kirin_http.Body.pp_error error)
  in
  match error with
  | Unreadable error -> unreadable error
  | Invalid errors ->
    (* [detail] is for everybody who shows nothing else of a problem. *)
    answer ~detail:(Schema.Error.summary errors) (Schema.Error.to_json errors)
  | Not_json ->
    one "not_json" "the Content-Type is neither application/json nor a type that ends in +json"
  | Not_a_form ->
    one "not_a_form"
      "the Content-Type is neither application/x-www-form-urlencoded nor multipart/form-data"
  | Bad_form (Too_many_fields _ as error) -> one "too_many_fields" (Urlencoded.error_message error)
  | Bad_upload error ->
    let text = Multipart.error_message error in
    (match error with
     | Not_multipart -> one "not_multipart" text
     | Bad_boundary -> one "bad_boundary" text
     | Too_many_parts _ -> one "too_many_parts" text
     | Header_too_large _ -> one "header_too_large" text
     | Field_too_large { name; max_field_bytes = _ } -> one ~path:[ name ] "field_too_large" text
     | Cut_off -> one "cut_off" text
     | Malformed_part -> one "malformed_part" text
     | Unreadable error -> unreadable error)
