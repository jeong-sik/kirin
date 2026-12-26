(* Tools, resources and prompts, as {!Server} uses them. [entry] is what clients
   see in a list of them. *)

module Schema = Kirin.Schema

type 'p tool = {
  name : string;
  entry : Yojson.Safe.t;
  (* Takes the arguments. A mistake is a result too: the model reads it and tries
     something else. *)
  call : Content.members -> 'p Call.t -> Call.outcome * Content.members;
}

(* The variables or arguments, each with the values that it can have. There are
   none for one that can have any. *)
type choices = (string * string list) list

(* What a resource has at an address. *)
type found =
  | Elsewhere  (* It is the address of another one. *)
  | Nothing
  | Document of Yojson.Safe.t

type 'p resource = {
  address : string;  (* a URI, or a template of URIs *)
  entry : Yojson.Safe.t;
  choices : choices;
  read : string -> 'p Call.t -> found;
}

type 'p prompt = {
  name : string;
  entry : Yojson.Safe.t;
  choices : choices;
  (* Takes the arguments. The error is for the client. *)
  get : (string * string) list -> 'p Call.t -> (Content.members, string) result;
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

(* A JSON Schema goes to clients. It has texts of the application in it, too.
   [std]: numbers that JSON does not have are an error. *)
let check_json ~fn (json : Yojson.Safe.t) =
  match Yojson.Safe.to_string ~std:true json with
  | text when String.is_valid_utf_8 text -> json
  | _ -> invalid_arg (Printf.sprintf "Mcp.%s: there is a text in a schema that is not UTF-8" fn)
  | exception Yojson.Json_error why -> invalid_arg (Printf.sprintf "Mcp.%s: a schema: %s" fn why)

let json_schema ~fn schema = check_json ~fn (Schema.json_schema schema)

(* Tools *)

let longest_name = 128

let is_name_character = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' | '.' -> true
  | _ -> false

let check_name ~fn name =
  let length = String.length name in
  if length = 0 || length > longest_name || not (String.for_all is_name_character name) then
    invalid_arg
      (Printf.sprintf "Mcp.%s: %S: a name has 1 to %d letters, digits, _, - and ." fn name longest_name)

let contents parts : Content.members = [ ("content", `List (List.map Content.to_json parts)) ]

(* The model reads [why]. *)
let failed why = contents [ Content.text why ] @ [ ("isError", `Bool true) ]

let refused errors =
  let why = "Invalid arguments:\n" ^ in_words errors in
  (Call.Refused why, failed why)

(* What a function of the application has returned. *)
let result_of members = function
  | Ok value -> (Call.Answered, members value)
  | Error why -> (Call.Failed why, failed why)

let any_tool ~fn ?title ?read_only ?destructive ?idempotent ?open_world ?output ~description ~input name call =
  check_name ~fn name;
  let hint (name, value) = Option.map (fun value -> (name, `Bool value)) value in
  let hints =
    List.filter_map hint
      [ ("readOnlyHint", read_only); ("destructiveHint", destructive);
        ("idempotentHint", idempotent); ("openWorldHint", open_world) ]
  in
  let entry =
    [ ("name", `String name) ]
    @ optional ~fn "title" title
    @ [ string ~fn "description" description; ("inputSchema", input) ]
    @ (match output with None -> [] | Some schema -> [ ("outputSchema", schema) ])
    @ match hints with [] -> [] | hints -> [ ("annotations", `Assoc hints) ]
  in
  Tool { name; entry = `Assoc entry; call }

let tool ?title ?read_only ?destructive ?idempotent ?open_world ~description name input run =
  let fn = "tool" in
  let input = Schema.obj ~additional:false input in
  any_tool ~fn ?title ?read_only ?destructive ?idempotent ?open_world ~description name
    ~input:(json_schema ~fn input) (fun arguments call ->
      match Schema.decode input (`Assoc arguments) with
      | Error errors -> refused errors
      | Ok input -> result_of contents (run call input))

let structured_tool ?title ?read_only ?destructive ?idempotent ?open_world ~description ~output name input run =
  let fn = "structured_tool" in
  let input = Schema.obj ~additional:false input in
  let output = Schema.obj ~additional:false output in
  let members json =
    match Schema.decode output json with
    (* [std]: it raises when there is a number in it that JSON does not have. *)
    | Ok _ ->
      contents [ Content.text (Yojson.Safe.to_string ~std:true json) ] @ [ ("structuredContent", json) ]
    | Error errors ->
      invalid_arg
        (Printf.sprintf "Mcp.structured_tool: %S has a result that its output does not allow: %s" name
           (in_words errors))
  in
  any_tool ~fn ?title ?read_only ?destructive ?idempotent ?open_world ~description name
    ~input:(json_schema ~fn input) ~output:(json_schema ~fn output) (fun arguments call ->
      match Schema.decode input (`Assoc arguments) with
      | Error errors -> refused errors
      | Ok input -> result_of members (run call input))

(* With this in the schema of an input, clients repeat an argument in a header of
   their request, for a proxy to read. A server has to compare the two then. *)
let header_of_an_argument = "x-mcp-header"

let rec has_member name : Yojson.Safe.t -> bool = function
  | `Assoc members ->
    List.exists (fun (other, value) -> String.equal other name || has_member name value) members
  | `List items -> List.exists (has_member name) items
  | _ -> false

let json_tool ?title ?read_only ?destructive ?idempotent ?open_world ~description name input run =
  let fn = "json_tool" in
  let refuse why = invalid_arg (Printf.sprintf "Mcp.json_tool: the input of %S %s" name why) in
  (match input with
   | `Assoc members when List.assoc_opt "type" members = Some (`String "object") -> ()
   | _ -> refuse {|has no "type": "object"|});
  if has_member header_of_an_argument input then
    refuse ("has " ^ header_of_an_argument ^ " in it, and nobody here looks at such a header");
  any_tool ~fn ?title ?read_only ?destructive ?idempotent ?open_world ~description name
    ~input:(check_json ~fn input) (fun arguments call -> result_of contents (run call (`Assoc arguments)))

(* What a declaration says about its fields, read from its JSON Schema. *)

type field = { name : string; description : string option; is_required : bool; choices : string list }

let member name : Yojson.Safe.t -> Yojson.Safe.t option = function
  | `Assoc members -> List.assoc_opt name members
  | _ -> None

let texts = function
  | Some (`List items) -> List.filter_map (function `String text -> Some text | _ -> None) items
  | Some _ | None -> []

(* The values of an [enum]. One that may also be null is in an [anyOf]. *)
let rec choices_in property =
  match member "anyOf" property with
  | Some (`List schemas) -> List.concat_map choices_in schemas
  | Some _ | None -> texts (member "enum" property)

let fields_of ~fn declaration =
  let schema = json_schema ~fn (Schema.obj declaration) in
  let required = texts (member "required" schema) in
  let field (name, property) =
    let description = match member "description" property with Some (`String text) -> Some text | _ -> None in
    { name; description; is_required = List.mem name required; choices = choices_in property }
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

let found_at ~fn ?mime uri = function
  | None -> Nothing
  | Some document -> Document (Content.document_to_json ~fn ?mime ~uri document)

let resource ?title ?description ?mime ~name address read =
  let fn = "resource" in
  check_address ~fn address;
  let read uri call = if String.equal uri address then found_at ~fn ?mime uri (read call) else Elsewhere in
  Resource
    { address; entry = resource_entry ~fn ~key:"uri" ?title ?description ?mime ~name address;
      choices = []; read }

let template ?title ?description ?mime ~name address variables read =
  let fn = "template" in
  check_address ~fn address;
  let parsed = Uri_template.parse address in
  let fields = fields_of ~fn variables in
  let sorted = List.sort String.compare in
  if sorted (List.map (fun field -> field.name) fields) <> sorted (Uri_template.variables parsed) then
    invalid_arg (Printf.sprintf "Mcp.template: %S does not have the variables that are declared" address);
  let read uri call =
    match Option.map (Schema.decode_pairs variables) (Uri_template.values parsed uri) with
    | Some (Ok variables) -> found_at ~fn ?mime uri (read call variables)
    | Some (Error _) | None -> Elsewhere
  in
  Template
    { address; entry = resource_entry ~fn ~key:"uriTemplate" ?title ?description ?mime ~name address;
      choices = choices_of fields; read }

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
  let get values call =
    match Schema.decode_pairs arguments values with
    | Error errors -> Error ("Invalid arguments: " ^ in_words errors)
    | Ok arguments -> (
      match build call arguments with
      | Error why -> Error (Content.checked ~fn "error" why)
      | Ok messages ->
        Ok (description @ [ ("messages", `List (List.map Content.message_to_json messages)) ]))
  in
  Prompt { name; entry = `Assoc entry; choices = choices_of fields; get }
