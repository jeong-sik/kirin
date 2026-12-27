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

let in_words { route; _ } =
  Printf.sprintf "%s %S" (Http.Method.to_string (Router.meth route)) (Router.pattern route)

let rec refuse_pairs same why = function
  | [] -> ()
  | one :: others ->
    Option.iter
      (fun other ->
        invalid_arg (Printf.sprintf "Kirin.Api: %s and %s %s" (in_words one) (in_words other) why))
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

let keywords definitions (Operation.Any schema) = Schema.Private.describe definitions schema
let schema definitions described : json = `Assoc (keywords definitions described)
let content content_type members = member "content" (`Assoc [ (content_type, `Assoc members) ])

(* The keywords of a schema for a place that has nothing for an empty value. [rule] counts
   what is in one. *)
let with_at_least_one rule definitions (Operation.Any schema as described) =
  let keywords = keywords definitions described in
  if Schema.Private.has_empty schema then List.remove_assoc rule keywords @ member rule (`Int 1)
  else keywords

(* An empty segment is no parameter, so the request would go to another route. *)
let segment = with_at_least_one "minLength"

(* A list as its name once for each item: an empty one is a name that is not there. *)
let items ~is_required definitions described =
  if is_required then with_at_least_one "minItems" definitions described
  else keywords definitions described

let as_name_and_value = member "style" (text "form") @ member "explode" (`Bool true)

let place_name : Operation.place -> string = function
  | In_path -> "path"
  | In_query -> "query"
  | In_header -> "header"

let parameter definitions (parameter : Operation.parameter) : json =
  let { Operation.place; name; schema = described; is_required; description; written } = parameter in
  let as_schema keywords = member "schema" (`Assoc keywords) in
  `Assoc
    (List.concat
       [ member "name" (text name);
         member "in" (text (place_name place));
         optional "description" description;
         (if is_required then member "required" (`Bool true) else []);
         (match written, place with
          | As_text, In_path -> as_schema (segment definitions described)
          | As_text, (In_query | In_header) -> as_schema (keywords definitions described)
          | As_items, (In_path | In_query | In_header) ->
            as_name_and_value @ as_schema (items ~is_required definitions described)
          | As_json, (In_path | In_query | In_header) ->
            content Operation.json_type (as_schema (keywords definitions described))) ])

(* https://spec.openapis.org/oas/v3.1.1.html#encoding-object: only for a field that would be
   taken for something else without it. *)
let encoding media_type ({ name; carried; _ } : Operation.form_field) =
  object_unless_empty name
    (match carried with
     | One Upload | Each Upload -> []
     | One Json_text | Each Json_text -> member "contentType" (text Operation.json_type)
     (* In a part of a [multipart] body, it would put a [%20] in the place of each space. *)
     | Each (Plain _) when media_type = form_type -> as_name_and_value
     | One (Plain { has_type = true }) | Each (Plain { has_type = true }) -> []
     | One (Plain { has_type = false }) | Each (Plain { has_type = false }) ->
       member "contentType" (text Schema.Private.plain_type))

(* A file has no place in the other type of a form, and OpenAPI does not say how it has a
   list of objects. *)
let needs_multipart ({ carried; _ } : Operation.form_field) =
  match carried with
  | One Upload | Each (Upload | Json_text) -> true
  | One (Plain _ | Json_text) | Each (Plain _) -> false

(* The fields of a form as the members of an object. *)
let form_schema definitions fields : json =
  let property ({ name; schema; is_required; description; carried } : Operation.form_field) =
    let keywords =
      match carried with
      | Each _ -> items ~is_required definitions schema
      | One _ -> keywords definitions schema
    in
    (name, `Assoc (keywords @ optional "description" description))
  in
  let required =
    List.filter (fun (field : Operation.form_field) -> field.is_required) fields
    |> List.map (fun (field : Operation.form_field) -> text field.name)
  in
  `Assoc
    (List.concat
       [ member "type" (text "object");
         member "properties" (`Assoc (List.map property fields));
         list_unless_empty "required" required ])

let body definitions (body : Operation.body) =
  let content =
    match body with
    | Json_body described -> content Operation.json_type (member "schema" (schema definitions described))
    | Form_body fields ->
      let form media_type =
        ( media_type,
          `Assoc
            (member "schema" (form_schema definitions fields)
             @ object_unless_empty "encoding" (List.concat_map (encoding media_type) fields)) )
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

(* The two types in which {!Response.to_http} writes one. The page has a schema, too: a
   program that makes a client takes content without one for anything, and then no error
   would have a type. *)
let problem_types definitions : members =
  let as_json = schema definitions (Operation.Any Operation.problem_schema) in
  [
    (Problem.json_type, `Assoc (member "schema" as_json));
    (Operation.problem_page_type, `Assoc (member "schema" (`Assoc (member "type" (text "string")))));
  ]

let problem definitions : json =
  `Assoc
    (member "description" (text "An error, as RFC 9457 describes it.")
     @ member "content" (`Assoc (problem_types definitions)))

let answer definitions ({ status; description; content = declared } : Operation.answer) =
  let code = string_of_int (Http.Status.to_int status) in
  let words =
    match description, Kirin_http.Reason_phrase.of_status status with
    | Some words, _ | None, Some words -> words
    | None, None -> code
  in
  let declared : members =
    match declared with
    | Nothing | Problem -> []
    | Json_content described ->
      [ (Operation.json_type, `Assoc (member "schema" (schema definitions described))) ]
    | Other_content content_type -> [ (content_type, `Assoc []) ]
  in
  let content =
    match declared, Operation.is_error status with
    | [], false -> []
    | _ :: _, false -> member "content" (`Assoc declared)
    | [], true -> problem_reference
    (* Kirin answers with a problem before the handler runs, whatever a route has declared
       for the same status. *)
    | _ :: _, true ->
      let is_new (name, _) = not (List.mem_assoc name declared) in
      member "content" (`Assoc (declared @ List.filter is_new (problem_types definitions)))
  in
  (code, `Assoc (member "description" (text words) @ content))

let responses definitions answers : json =
  `Assoc (List.map (answer definitions) answers @ [ ("default", `Assoc problem_reference) ])

(* All of it *)

let operation definitions ({ operation; id; _ } as entry) : json =
  let definitions = Schema.Private.used_by (in_words entry) definitions in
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
  let problem = problem (Schema.Private.used_by "the errors of all routes" definitions) in
  let paths = paths definitions entries in
  let info =
    member "title" (text title) @ optional "description" description @ member "version" (text version)
  in
  let components =
    List.concat
      [ member "schemas" (`Assoc (Schema.Private.defined definitions));
        member "responses" (`Assoc [ (problem_name, problem) ]);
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
