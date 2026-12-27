(* https://spec.openapis.org/oas/v3.1.1.html *)

module Path = Router.Private

type json = Yojson.Safe.t
type members = (string * json) list

let openapi_version = "3.1.1"
let form_type = "application/x-www-form-urlencoded"
let multipart_type = "multipart/form-data"
let text value : json = `String value
let member name value : members = [ (name, value) ]
let optional name = Option.fold ~none:[] ~some:(fun value -> member name (text value))
let list_unless_empty name = function [] -> [] | items -> member name (`List items)
let object_unless_empty name = function [] -> [] | members -> member name (`Assoc members)

(* A route and what it says about itself, with the names that it has in the document. *)
type entry = {
  route : Router.route;
  operation : Operation.t;
  meth : string;
  path : string;
  hierarchy : string;  (* [path] without the names of the parameters *)
  id : string;
}

(* [parameter name] is what stands for a parameter. *)
let path_with parameter segments =
  List.map
    (function
      | Path.Literal text -> "/" ^ Uri.pct_encode ~component:`Path text
      | Path.Parameter name -> "/{" ^ parameter name ^ "}")
    segments
  |> String.concat ""

(* It depends on this route alone. So it stays the same when others come and go, and with
   it the names in the programs that somebody has made of the document. *)
let default_id meth segments =
  let word = function
    | Path.Literal text -> text
    | Path.Parameter name -> "by_" ^ name
  in
  meth :: List.filter (fun word -> word <> "") (List.map word segments)
  |> String.concat "_"
  |> String.map (function
       | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '\128' .. '\255') as c -> c
       | _ -> '_')

let entry (route, (operation : Operation.t)) =
  let meth = String.lowercase_ascii (Http.Method.to_string (Router.meth route)) in
  let segments = Path.segments route in
  {
    route;
    operation;
    meth;
    path = path_with Fun.id segments;
    hierarchy = path_with (fun _ -> "") segments;
    id = Option.value operation.id ~default:(default_id meth segments);
  }

let rec refuse_pairs same why = function
  | [] -> ()
  | one :: others ->
    let describe { route; _ } =
      Printf.sprintf "%s %S" (Http.Method.to_string (Router.meth route)) (Router.pattern route)
    in
    Option.iter
      (fun other ->
        invalid_arg (Printf.sprintf "Kirin.Api: %s and %s %s" (describe one) (describe other) why))
      (List.find_opt (same one) others);
    refuse_pairs same why others

let check entries =
  refuse_pairs
    (fun one other -> one.id = other.id)
    "have the same id. Give one of them another ~id" entries;
  refuse_pairs
    (fun one other -> one.hierarchy = other.hierarchy && one.path <> other.path)
    "have one path, for OpenAPI. Give the parameters the same names" entries

(* What a route reads *)

let schema definitions (Operation.Any schema) : json =
  `Assoc (Schema.Private.describe definitions schema)

let content content_type members = member "content" (`Assoc [ (content_type, `Assoc members) ])

(* A list as [name=1&name=2]. *)
let as_name_and_value = member "style" (text "form") @ member "explode" (`Bool true)

let place_name : Operation.place -> string = function
  | In_path -> "path"
  | In_query -> "query"
  | In_header -> "header"

let parameter definitions (parameter : Operation.parameter) : json =
  let { Operation.place; name; schema = described; is_required; description; written } = parameter in
  let as_schema = member "schema" (schema definitions described) in
  `Assoc
    (List.concat
       [ member "name" (text name);
         member "in" (text (place_name place));
         optional "description" description;
         (if is_required then member "required" (`Bool true) else []);
         (match written with
          | As_text -> as_schema
          | As_items -> as_name_and_value @ as_schema
          | As_json -> content Operation.json_type as_schema) ])

(* Whether the keywords say of which type a value is, or an item of a list. *)
let rec has_type keywords =
  match List.assoc_opt "items" keywords with
  | Some (`Assoc item) -> has_type item
  | Some _ | None -> List.mem_assoc "type" keywords

(* https://spec.openapis.org/oas/v3.1.1.html#encoding-object: only for a field that would be
   taken for something else without it. One that has no type would be binary. *)
let encoding definitions media_type ({ name; schema = Any schema; carried } : Operation.form_field) =
  object_unless_empty name
    (match carried with
     | One Upload | Each Upload -> []
     | One Json_text | Each Json_text -> member "contentType" (text Operation.json_type)
     (* In a part of a [multipart] body, it would put a [%20] in the place of each space. *)
     | Each Plain when media_type = form_type -> as_name_and_value
     | One Plain | Each Plain ->
       if has_type (Schema.Private.describe definitions schema) then []
       else member "contentType" (text "text/plain"))

(* A file has no place in the other type of a form, and OpenAPI does not say how it has a
   list of objects. *)
let needs_multipart ({ carried; _ } : Operation.form_field) =
  match carried with
  | One Upload | Each (Upload | Json_text) -> true
  | One (Plain | Json_text) | Each Plain -> false

let body definitions (body : Operation.body) =
  let content =
    match body with
    | Json_body described -> content Operation.json_type (member "schema" (schema definitions described))
    | Form_body { schema = described; fields } ->
      let form media_type =
        ( media_type,
          `Assoc
            (member "schema" (schema definitions described)
             @ object_unless_empty "encoding"
                 (List.concat_map (encoding definitions media_type) fields)) )
      in
      let types =
        if List.exists needs_multipart fields then [ multipart_type ]
        else [ form_type; multipart_type ]
      in
      member "content" (`Assoc (List.map form types))
  in
  member "requestBody" (`Assoc (member "required" (`Bool true) @ content))

(* Who asks *)

let scheme_name : Operation.credentials -> string = function
  | Authorization scheme -> "authorization_" ^ String.lowercase_ascii scheme
  | Header name -> "header_" ^ String.lowercase_ascii name
  | Cookie name -> "cookie_" ^ name

let scheme (credentials : Operation.credentials) : json =
  let key place name = [ ("type", text "apiKey"); ("in", text place); ("name", text name) ] in
  `Assoc
    (match credentials with
     | Authorization scheme ->
       [ ("type", text "http"); ("scheme", text (String.lowercase_ascii scheme)) ]
     | Header name -> key "header" name
     | Cookie name -> key "cookie" name)

(* A request has to have all names of one of these lists: one of each item of
   [credentials]. *)
let requirements credentials =
  let with_one_of alternatives lists =
    List.concat_map
      (fun names -> List.map (fun one -> List.sort_uniq String.compare (scheme_name one :: names)) alternatives)
      lists
  in
  let add lists names = if List.mem names lists then lists else lists @ [ names ] in
  List.fold_left (fun lists alternatives -> with_one_of alternatives lists) [ [] ] credentials
  |> List.fold_left add []

let security credentials =
  let requirement names : json = `Assoc (List.map (fun name -> (name, `List [])) names) in
  if List.is_empty credentials then []
  else member "security" (`List (List.map requirement (requirements credentials)))

(* What it answers *)

let problem_name = "Problem"
let problem_reference = member "$ref" (text ("#/components/responses/" ^ problem_name))

(* What {!Problem} and {!Input.response} write. *)
let problem_schema =
  let open Schema in
  let mistake =
    let+ _ = field "path" ~description:"The field, such as items.0.name, or root." (string ())
    and+ _ = field "message" ~description:"For people." (string ())
    and+ _ = field "code" ~description:"For programs, such as required_field." (string ()) in
    ()
  in
  obj
    (let+ _ =
       optional_field "type" (string ())
         ~description:"A URI for this kind of problem. Without it, the status says all."
     and+ _ = field "title" (string ()) ~description:"The kind of problem, in a few words."
     and+ _ = field "status" (int ~minimum:400 ~maximum:599 ())
     and+ _ =
       optional_field "detail" (string ()) ~description:"What is wrong with this request, for people."
     and+ _ =
       optional_field "errors" (list (obj mistake))
         ~description:"Everything that is wrong with what the request has sent."
     in
     ())

let problem definitions : json =
  `Assoc
    (member "description" (text "An error, as RFC 9457 describes it.")
     @ content Problem.json_type (member "schema" (schema definitions (Operation.Any problem_schema))))

let answer definitions ({ status; description; content = declared } : Operation.answer) =
  let code = string_of_int (Http.Status.to_int status) in
  let words =
    match description, Kirin_http.Reason_phrase.of_status status with
    | Some words, _ | None, Some words -> words
    | None, None -> code
  in
  let description = member "description" (text words) in
  ( code,
    `Assoc
      (match declared with
       | Nothing -> description
       | Json_content described ->
         description @ content Operation.json_type (member "schema" (schema definitions described))
       | Other_content content_type -> description @ content content_type []
       | Problem -> problem_reference @ description) )

let responses definitions answers : json =
  `Assoc (List.map (answer definitions) answers @ [ ("default", `Assoc problem_reference) ])

(* All of it *)

let operation definitions { operation; id; _ } : json =
  `Assoc
    (List.concat
       [ optional "summary" operation.summary;
         optional "description" operation.description;
         list_unless_empty "tags" (List.map text operation.tags);
         member "operationId" (text id);
         list_unless_empty "parameters" (List.map (parameter definitions) operation.parameters);
         Option.fold operation.body ~none:[] ~some:(body definitions);
         security operation.credentials;
         member "responses" (responses definitions operation.answers) ])

(* Each path once, where it comes first, with all of its operations. *)
let paths definitions entries =
  let add paths ({ path; meth; _ } as entry) =
    let operations = Option.value (List.assoc_opt path paths) ~default:[] in
    let operations = operations @ member meth (operation definitions entry) in
    if List.mem_assoc path paths then
      List.map (fun (other, before) -> (other, if other = path then operations else before)) paths
    else paths @ [ (path, operations) ]
  in
  List.fold_left add [] entries |> List.map (fun (path, operations) -> (path, `Assoc operations))

let schemes entries =
  List.concat_map (fun { operation; _ } -> List.concat operation.credentials) entries
  |> List.map (fun credentials -> (scheme_name credentials, scheme credentials))
  |> List.sort_uniq (fun (one, _) (other, _) -> String.compare one other)

let document ?description ?(servers = []) ~title ~version routes : json =
  let entries = List.map entry (Router.Private.described routes) in
  check entries;
  let definitions = Schema.Private.definitions "#/components/schemas/" in
  let paths = paths definitions entries in
  let info =
    member "title" (text title) @ optional "description" description @ member "version" (text version)
  in
  let components =
    List.concat
      [ object_unless_empty "schemas" (Schema.Private.defined definitions);
        member "responses" (`Assoc [ (problem_name, problem definitions) ]);
        object_unless_empty "securitySchemes" (schemes entries) ]
  in
  let server url : json = `Assoc [ ("url", text url) ] in
  `Assoc
    (List.concat
       [ member "openapi" (text openapi_version);
         member "info" (`Assoc info);
         list_unless_empty "servers" (List.map server servers);
         member "paths" (`Assoc paths);
         member "components" (`Assoc components) ])
