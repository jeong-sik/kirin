type t = {
  document : string;
  operation_name : string option;
  variables : (string * Yojson.Safe.t) list;
}

type problem =
  | Not_json of string
  | Not_a_request of string

let ( let* ) = Result.bind
let wrong format = Printf.ksprintf (fun why -> Error (Not_a_request why)) format

(* Of two values, whoever has looked at the request before may have seen the other one. *)
let at_most_one name = function
  | [] -> Ok None
  | [ value ] -> Ok (Some value)
  | _ :: _ :: _ -> wrong "%s is there more than once" name

let as_fields name : Yojson.Safe.t option -> _ = function
  | None | Some `Null -> Ok []
  | Some (`Assoc fields) -> Ok fields
  | Some _ -> wrong "%s has to be an object" name

(* An empty text for something optional counts as nothing. *)
let make ~text ~fields =
  let* document = text "query" in
  let* operation_name = text "operationName" in
  let* variables = fields "variables" in
  let* (_ : (string * Yojson.Safe.t) list) = fields "extensions" in
  match document with
  | None -> wrong "query is missing"
  | Some document ->
    let operation_name = if operation_name = Some "" then None else operation_name in
    Ok { document; operation_name; variables }

let of_json : Yojson.Safe.t -> (t, problem) result = function
  | `Assoc given ->
    let find name =
      at_most_one name
        (List.filter_map
           (fun (key, value) -> if String.equal key name then Some value else None)
           given)
    in
    let text name =
      let* value = find name in
      match value with
      | None | Some `Null -> Ok None
      | Some (`String text) -> Ok (Some text)
      | Some _ -> wrong "%s has to be a text" name
    in
    let fields name =
      let* value = find name in
      as_fields name value
    in
    make ~text ~fields
  | _ -> wrong "A request has to be an object, with the document as query"

let of_query req =
  let text name = at_most_one name (Kirin.Request.query_all name req) in
  let fields name =
    let* text = text name in
    match text with
    | None | Some "" -> Ok []
    | Some text -> (
        match Kirin.Json.parse text with
        | Ok json -> as_fields name (Some json)
        | Error error ->
          Error (Not_json (name ^ " is not JSON: " ^ Kirin.Json.error_message error)))
  in
  make ~text ~fields
