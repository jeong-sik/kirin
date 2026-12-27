type any = Schema.Private.any = Any : 'a Schema.t -> any
type place = In_path | In_query | In_header
type written = As_text | As_items | As_json

type parameter = {
  place : place;
  name : string;
  schema : any;
  is_required : bool;
  description : string option;
  written : written;
}

type form_field = {
  name : string;
  schema : any;
  is_required : bool;
  description : string option;
  carried : Schema.Private.carried;
}

type body = Json_body of any | Form_body of form_field list

type credentials = Authorization of string | Header of string | Cookie of string

type part =
  | Parameters : place * 'a Schema.fields -> part
  | Json : 'a Schema.t -> part
  | Form : 'a Schema.fields -> part
  | One_of : credentials list -> part

type content =
  | Nothing
  | Json_content of any
  | Other_content of string
  | Problem

type answer = { status : Http.Status.t; description : string option; content : content }
type meth = [ `DELETE | `GET | `HEAD | `OPTIONS | `PATCH | `POST | `PUT | `TRACE ]

type t = {
  meth : meth;
  summary : string option;
  description : string option;
  tags : string list;
  id : string option;
  parameters : parameter list;
  body : body option;
  credentials : credentials list list;
  answers : answer list;
}

let json_type = "application/json"

let media_type = function
  | Nothing -> None
  | Json_content _ -> Some json_type
  | Other_content media_type -> Some media_type
  | Problem -> Some Problem.json_type

let is_error status = Http.Status.to_int status >= Http.Status.to_int `Bad_request

let problem_schema =
  let open Schema in
  let mistake =
    let+ _ = field "path" ~description:"The field, such as items.0.name, or root." (string ())
    and+ _ = field "message" ~description:"For people." (string ())
    and+ _ = field "code" ~description:"For programs, such as required_field." (string ()) in
    ()
  in
  named "ProblemDetails"
    (obj
       (let+ _ =
          optional_field "type" (string ())
            ~description:"A URI for this kind of problem. Without it, the status says all."
        and+ _ = field "title" (string ()) ~description:"The kind of problem, in a few words."
        and+ _ = field "status" (int ~minimum:400 ~maximum:599 ())
        and+ _ =
          optional_field "detail" (string ())
            ~description:"What is wrong with this request, for people."
        and+ _ =
          optional_field "errors" (list (obj mistake))
            ~description:"Everything that is wrong with what the request has sent."
        in
        ()))

let problem_page_type = "text/html"

let refuse (meth : meth) pattern why =
  let meth = Http.Method.to_string (meth :> Http.Method.t) in
  invalid_arg (Printf.sprintf "Kirin.Api: %s %S %s" meth pattern why)

(* It becomes a part of a name under [components], like that of a schema. *)
let check_credentials (Authorization name | Header name | Cookie name) =
  if not (Pattern.matches Schema_type.definition_name name) then
    invalid_arg
      (Printf.sprintf "Kirin.Api.custom: %S has other characters than letters, digits, . _ and -"
         name)

(* What OpenAPI has no words for *)

let only_forms_have_files = "has a file in it, and only a form can have one"

let why_not : Schema.Private.obstacle -> string = function
  | Null ->
    "can be null, which nobody can write there. Schema.optional_field is for what may be missing"
  | Mixed -> "is a plain text for some of its values, and something else for others"

let written place schema =
  if Schema.Private.has_file schema then Error only_forms_have_files
  else
    match Schema.Private.carried schema, place with
    | Ok (One (Plain _)), (In_path | In_query | In_header) -> Ok As_text
    | Ok (One Json_text), (In_path | In_query | In_header) -> Ok As_json
    | Ok (Each (Plain _)), In_query -> Ok As_items
    | Ok (Each (Plain _)), (In_path | In_header) -> Error "is a list, and this place has one value"
    | Ok (Each Json_text), (In_path | In_query | In_header) ->
      Error "is a list of values that are JSON, and only a form can have one"
    | Ok (One Upload | Each Upload), (In_path | In_query | In_header) -> Error only_forms_have_files
    | Error obstacle, (In_path | In_query | In_header) -> Error (why_not obstacle)

let carried_in_form schema =
  match Schema.Private.carried schema with
  | Ok (One Json_text | Each Json_text) when Schema.Private.has_file schema ->
    Error "is JSON with a file in it, and JSON has none"
  | Ok carried -> Ok carried
  | Error obstacle -> Error (why_not obstacle)

(* https://spec.openapis.org/oas/v3.1.1.html#parameter-object: what is said there about
   the first three is ignored, and there is no rule for the last one. *)
let described_elsewhere = [ "accept"; "authorization"; "content-type"; "cookie" ]

let check_header_name name =
  if not (Kirin_http.Field.is_token name) then Error "has a name that no header has"
  else if List.mem (String.lowercase_ascii name) described_elsewhere then
    Error "is one that OpenAPI describes in another place"
  else Ok ()

(* Making one *)

let in_words place name =
  match place with
  | In_path -> Printf.sprintf "the parameter %S of the path" name
  | In_query -> Printf.sprintf "the parameter %S of the query" name
  | In_header -> Printf.sprintf "the header %S" name

let rec first_twice = function
  | [] -> None
  | one :: others -> if List.mem one others then Some one else first_twice others

let make meth ~pattern ?summary ?description ?(tags = []) ?id parts (answers : answer list) =
  let refuse why = refuse meth pattern why in
  let or_refuse what = function
    | Ok value -> value
    | Error why -> refuse (Printf.sprintf "cannot be described: %s %s" what why)
  in
  let check_json what (Any schema) =
    if Schema.Private.has_file schema then or_refuse what (Error only_forms_have_files)
  in
  let parameter place { Schema.Private.name; schema = Any schema; is_required; description } =
    let what = in_words place name in
    if place = In_header then or_refuse what (check_header_name name);
    {
      place;
      name;
      schema = Any schema;
      is_required = is_required || place = In_path;
      description;
      written = or_refuse what (written place schema);
    }
  in
  let parameters =
    List.concat_map
      (function
        | Parameters (place, fields) -> List.map (parameter place) (Schema.Private.fields fields)
        | Json _ | Form _ | One_of _ -> [])
      parts
  in
  (* The names of headers ignore case. *)
  let place_and_name ({ place; name; _ } : parameter) =
    (place, if place = In_header then String.lowercase_ascii name else name)
  in
  Option.iter
    (fun (place, name) -> refuse (Printf.sprintf "reads %s twice" (in_words place name)))
    (first_twice (List.map place_and_name parameters));
  let form_field { Schema.Private.name; schema = Any schema; is_required; description } =
    let what = Printf.sprintf "the field %S of the form" name in
    let carried = or_refuse what (carried_in_form schema) in
    { name; schema = Any schema; is_required; description; carried }
  in
  let body_of = function
    | Json schema ->
      check_json "the body" (Any schema);
      Some (Json_body (Any schema))
    | Form fields -> Some (Form_body (List.map form_field (Schema.Private.fields fields)))
    | Parameters _ | One_of _ -> None
  in
  let body =
    match List.filter_map body_of parts, meth with
    | [], _ -> None
    | [ _ ], (`GET | `HEAD | `TRACE) ->
      refuse "reads a body, and a request with this method has none"
    | [ body ], (`DELETE | `OPTIONS | `PATCH | `POST | `PUT) -> Some body
    | _ :: _ :: _, _ -> refuse "reads two bodies, and a request has one"
  in
  let check_answer { status; content; description = _ } =
    let code = Http.Status.to_int status in
    if code < 100 || code > 599 then
      refuse (Printf.sprintf "answers with %d, which is no status" code);
    if code < Http.Status.to_int `OK && code <> Http.Status.to_int `Switching_protocols then
      refuse (Printf.sprintf "answers with %d, and that is not the status of a final response" code);
    match content with
    | Nothing -> ()
    | (Json_content _ | Other_content _ | Problem)
      when not (Kirin_http.Response.status_has_content status) ->
      refuse (Printf.sprintf "answers with a body and the status %d, which has none" code)
    | Json_content schema -> check_json (Printf.sprintf "the answer with %d" code) schema
    | Other_content media_type ->
      if not (Media_type.is_valid media_type) then
        refuse (Printf.sprintf "answers with the content type %S, which is none" media_type)
    | Problem ->
      if not (is_error status) then
        refuse (Printf.sprintf "answers with a problem and the status %d, which is no error" code)
  in
  if List.is_empty answers then refuse "does not say what it answers";
  List.iter check_answer answers;
  Option.iter
    (fun code -> refuse (Printf.sprintf "says twice what it answers with %d" code))
    (first_twice (List.map (fun (answer : answer) -> Http.Status.to_int answer.status) answers));
  let credentials =
    List.filter_map
      (function
        | One_of (_ :: _ as credentials) -> Some credentials
        | One_of [] | Parameters _ | Json _ | Form _ -> None)
      parts
  in
  { meth; summary; description; tags; id; parameters; body; credentials; answers }

let check_path ~pattern names t =
  let read =
    List.filter_map
      (fun ({ place; name; _ } : parameter) -> if place = In_path then Some name else None)
      t.parameters
  in
  let first_not_in others = List.find_opt (fun name -> not (List.mem name others)) in
  match first_not_in read names, first_not_in names read with
  | Some name, _ ->
    refuse t.meth pattern (Printf.sprintf "has the parameter %S, and no Api.path reads it" name)
  | None, Some name ->
    refuse t.meth pattern
      (Printf.sprintf "has an Api.path that reads %S, which is no parameter of it" name)
  | None, None -> ()
