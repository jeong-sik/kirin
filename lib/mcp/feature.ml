(* Tools, resources and prompts, as {!Server} uses them. [entry] is what clients
   see in a list of them. *)

module Schema = Kirin.Schema

type 'p tool = {
  name : string;
  entry : Yojson.Safe.t;
  (* Takes the arguments. Errors in them are a result too: the model reads it and
     tries again. *)
  call : Content.members -> 'p Call.t -> Content.members;
}

(* The variables or arguments, each with the values that it can have. There are
   none for one that can have any. *)
type choices = (string * string list) list

type 'p resource = {
  address : string;  (* a URI, or a template of URIs *)
  entry : Yojson.Safe.t;
  choices : choices;
  find : string -> ('p Call.t -> Yojson.Safe.t option) option;  (* [None] for the URI of another one *)
}

type 'p prompt = {
  name : string;
  entry : Yojson.Safe.t;
  choices : choices;
  (* Takes the arguments. The error says in words what is wrong with them. *)
  get : (string * string) list -> ('p Call.t -> Content.members, string) result;
}

type 'p t =
  | Tool of 'p tool
  | Resource of 'p resource
  | Template of 'p resource
  | Prompt of 'p prompt

let string = Content.string
let optional = Content.optional

(* One line for each: "days must be at most 7". *)
let in_words errors =
  let line (error : Schema.Error.t) =
    match error.path with
    | [] -> Schema.Error.message error
    | path -> String.concat "." path ^ " " ^ Schema.Error.message error
  in
  String.concat "\n" (List.map line errors)

(* The JSON Schema of a declaration. It has texts of the application in it, too. *)
let json_schema ~fn schema =
  let json = Schema.json_schema schema in
  if not (String.is_valid_utf_8 (Yojson.Safe.to_string json)) then
    invalid_arg (Printf.sprintf "Mcp.%s: there is a text in a schema that is not UTF-8" fn);
  json

(* Tools *)

let longest_name = 128

let is_name_character = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' | '.' -> true
  | _ -> false

let check_name name =
  let length = String.length name in
  if length = 0 || length > longest_name + 1 || not (String.for_all is_name_character name) then
    invalid_arg
      (Printf.sprintf "Mcp.tool: %S: a name has 1 to %d letters, digits, _, - and ." name longest_name)

let contents parts : Content.members = [ ("content", `List (List.map Content.to_json parts)) ]

(* The model reads [why]. *)
let failed why = contents [ Content.text why ] @ [ ("isError", `Bool true) ]

let any_tool ?title ?read_only ?destructive ?idempotent ?open_world ?output ~description name input run =
  check_name name;
  let input = Schema.obj ~additional:false input in
  let hint (name, value) = Option.map (fun value -> (name, `Bool value)) value in
  let hints =
    List.filter_map hint
      [ ("readOnlyHint", read_only); ("destructiveHint", destructive);
        ("idempotentHint", idempotent); ("openWorldHint", open_world) ]
  in
  let fn = "tool" in
  let entry =
    [ ("name", `String name) ]
    @ optional ~fn "title" title
    @ [ string ~fn "description" description; ("inputSchema", json_schema ~fn input) ]
    @ (match output with None -> [] | Some schema -> [ ("outputSchema", schema) ])
    @ match hints with [] -> [] | hints -> [ ("annotations", `Assoc hints) ]
  in
  let call arguments call =
    match Schema.decode input (`Assoc arguments) with
    | Error errors -> failed ("Invalid arguments:\n" ^ in_words errors)
    | Ok input -> (match run call input with Ok result -> result | Error why -> failed why)
  in
  Tool { name; entry = `Assoc entry; call }

let tool ?title ?read_only ?destructive ?idempotent ?open_world ~description name input run =
  any_tool ?title ?read_only ?destructive ?idempotent ?open_world ~description name input
    (fun call input -> Result.map contents (run call input))

let structured_tool ?title ?read_only ?destructive ?idempotent ?open_world ~description ~output name input run =
  let output = Schema.obj output in
  let result json =
    match Ok (Schema.decode output json) with
    (* [std]: it raises when there is a number in it that JSON does not have. *)
    | Ok _ ->
      contents [ Content.text (Yojson.Safe.to_string ~std:true json) ] @ [ ("structuredContent", json) ]
    | Error errors ->
      invalid_arg
        (Printf.sprintf "Mcp.structured_tool: %S has a result that its output does not allow: %s" name
           (in_words errors))
  in
  any_tool ?title ?read_only ?destructive ?idempotent ?open_world ~description name input
    ~output:(json_schema ~fn:"structured_tool" output)
    (fun call input -> Result.map result (run call input))

(* What a declaration says about its fields, read from its JSON Schema. *)

type field = { name : string; description : string option; is_required : bool; choices : string list }

let fields_of ~fn declaration =
  let member name : Yojson.Safe.t -> Yojson.Safe.t option = function
    | `Assoc members -> List.assoc_opt name members
    | _ -> None
  in
  let texts = function
    | Some (`List items) -> List.filter_map (function `String text -> Some text | _ -> None) items
    | Some _ | None -> []
  in
  let schema = json_schema ~fn (Schema.obj declaration) in
  let required = texts (member "required" schema) in
  let field (name, property) =
    let description = match member "description" property with Some (`String text) -> Some text | _ -> None in
    { name; description; is_required = List.mem name required; choices = texts (member "enum" property) }
  in
  match member "properties" schema with
  | Some (`Assoc properties) -> List.map field properties
  | Some _ | None -> []

let choices_of fields = List.map (fun field -> (field.name, field.choices)) fields

(* Resources *)

(* A letter, and then letters, digits and three other characters. *)
let is_scheme text =
  let is_letter = function 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false in
  let may_follow c = is_letter c || match c with '0' .. '9' | '+' | '-' | '.' -> true | _ -> false in
  text <> "" && is_letter text.[0] && String.for_all may_follow text

let check_address ~fn address =
  let is_uri_character c = c > ' ' && c < '\127' in
  let has_scheme =
    match String.split_on_char ':' address with
    | scheme :: _ :: _ -> is_scheme scheme
    | [ _ ] | [] -> false
  in
  if not (has_scheme && String.for_all is_uri_character address) then
    invalid_arg (Printf.sprintf "Mcp.%s: %S: an address has a scheme, such as docs://readme, and no spaces" fn address)

let resource_entry ~fn ~key ?title ?description ?mime ~name address : Yojson.Safe.t =
  `Assoc
    ([ (key, `String address); string ~fn "name" name ]
     @ optional ~fn "title" title @ optional ~fn "description" description @ optional ~fn "mimeType" mime)

let resource ?title ?description ?mime ~name address read =
  let fn = "resource" in
  check_address ~fn address;
  let find uri =
    if String.equal uri address then
      Some (fun call -> Option.map (Content.document_to_json ~fn ?mime ~uri) (read call))
    else None
  in
  Resource
    { address; entry = resource_entry ~fn ~key:"uri" ?title ?description ?mime ~name address;
      choices = []; find }

let template ?title ?description ?mime ~name address variables read =
  let fn = "template" in
  check_address ~fn address;
  let parsed = Uri_template.parse address in
  let fields = fields_of ~fn variables in
  let sorted = List.sort String.compare in
  if sorted (List.map (fun field -> field.name) fields) <> sorted (Uri_template.variables parsed) then
    invalid_arg (Printf.sprintf "Mcp.template: %S does not have the variables that are declared" address);
  let find uri =
    match Option.map (Schema.decode_pairs variables) (Uri_template.values parsed uri) with
    | Some (Ok variables) ->
      Some (fun call -> Option.map (Content.document_to_json ~fn ?mime ~uri) (read call variables))
    | Some (Error _) | None -> None
  in
  Template
    { address; entry = resource_entry ~fn ~key:"uriTemplate" ?title ?description ?mime ~name address;
      choices = choices_of fields; find }

(* Prompts *)

let prompt ?title ?description name arguments build =
  let fn = "prompt" in
  let fields = fields_of ~fn arguments in
  let argument field : Yojson.Safe.t =
    `Assoc
      ((("name", `String field.name) :: optional ~fn "description" field.description)
       @ [ ("required", `Bool field.is_required) ])
  in
  let description = optional ~fn "description" description in
  let entry =
    (string ~fn "name" name :: optional ~fn "title" title)
    @ description
    @ match fields with [] -> [] | fields -> [ ("arguments", `List (List.map argument fields)) ]
  in
  let get values =
    match Schema.decode_pairs arguments values with
    | Error errors -> Error (in_words errors)
    | Ok arguments ->
      Ok
        (fun call ->
          let messages = List.map Content.message_to_json (build call arguments) in
          description @ [ ("messages", `List messages) ])
  in
  Prompt { name; entry = `Assoc entry; choices = choices_of fields; get }
