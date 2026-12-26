type 'p plain = {
  info : Yojson.Safe.t;
  instructions : Content.members;  (* none, or one *)
  tools : 'p Feature.tool list;
  resources : 'p Feature.resource list;
  templates : 'p Feature.resource list;
  prompts : 'p Feature.prompt list;
}

type 'p t =
  | Plain of 'p plain
  | Chosen of ('p -> 'p t)

let check_unique what names =
  let rec check = function
    | name :: (next :: _ as others) ->
      if String.equal name next then
        invalid_arg (Printf.sprintf "Mcp.server: the %s %S is there twice" what name);
      check others
    | [ _ ] | [] -> ()
  in
  check (List.sort String.compare names)

let make ?title ?instructions ~name ~version features =
  let fn = "server" in
  let info =
    `Assoc
      ([ Content.string ~fn "name" name; Content.string ~fn "version" version ]
       @ Content.optional ~fn "title" title)
  in
  let instructions = Content.optional ~fn "instructions" instructions in
  let add (feature : _ Feature.t) t =
    match feature with
    | Tool tool -> { t with tools = tool :: t.tools }
    | Resource resource -> { t with resources = resource :: t.resources }
    | Template template -> { t with templates = template :: t.templates }
    | Prompt prompt -> { t with prompts = prompt :: t.prompts }
  in
  let nothing = { info; instructions; tools = []; resources = []; templates = []; prompts = [] } in
  let t = List.fold_right add features nothing in
  check_unique "tool" (List.map (fun (tool : _ Feature.tool) -> tool.name) t.tools);
  check_unique "address"
    (List.map (fun (resource : _ Feature.resource) -> resource.address) (t.resources @ t.templates));
  check_unique "prompt" (List.map (fun (prompt : _ Feature.prompt) -> prompt.name) t.prompts);
  Plain t

let choose server_of = Chosen server_of
let rec plain t principal = match t with Plain t -> t | Chosen server_of -> plain (server_of principal) principal

(* The server for the caller, or [None] when choosing it raises. The client may have
   left meanwhile, and the function of the application need not have noticed. Then
   the call is over here: in a cancelled fiber it would not begin, and nobody would
   hear of it. *)
let for_caller t watch =
  Watch.attempt watch ~what:"choosing a server" (fun () ->
    let chosen = plain t (Watch.principal watch) in
    Watch.check_fiber ();
    chosen)

let has = function [] -> false | _ :: _ -> true
let has_resources t = has t.resources || has t.templates

let capabilities t : string * Yojson.Safe.t =
  let capability name is_there = if is_there then [ (name, `Assoc []) ] else [] in
  ( "capabilities",
    `Assoc
      (capability "tools" (has t.tools)
       @ capability "resources" (has_resources t)
       @ capability "prompts" (has t.prompts)
       @ capability "completions" (has t.prompts || has t.templates)) )

type answer =
  | Unknown_method of Jsonrpc.error
  | At_once of Jsonrpc.reply
  | Work of (report:(Call.progress -> unit) -> Jsonrpc.reply)

(* Parameters *)

let ( let* ) = Result.bind
let invalid format = Printf.ksprintf (fun why -> Error (Jsonrpc.error Invalid_params why)) format

let text name members =
  match List.assoc_opt name members with
  | Some (`String text) -> Ok text
  | Some _ | None -> invalid "%s has to be a string" name

let members name params =
  match List.assoc_opt name params with
  | None -> Ok []
  | Some (`Assoc members) -> Ok members
  | Some _ -> invalid "%s has to be an object" name

let rec texts = function
  | [] -> Ok []
  | (name, value) :: others ->
    let* others = texts others in
    (match value with
     | `String text -> Ok ((name, text) :: others)
     | _ -> invalid "the argument %s has to be a string" name)

(* Results *)

(* A client that keeps a list finds out within this time that there are other tools
   now. *)
let seconds_to_keep_lists = 60

(* What the client may do with a result later: 2026-07-28 wants it for lists and
   for resources. Nobody passes a list on to other users: they may have another
   one. *)
let to_keep (era : Revision.era) ~seconds : Content.members =
  match era with
  | Legacy -> []
  | Modern -> [ ("ttlMs", `Int (seconds * 1000)); ("cacheScope", `String "private") ]

let complete t (era : Revision.era) (members : Content.members) : Content.members =
  match era with
  | Legacy -> members
  | Modern ->
    (("resultType", `String "complete") :: members)
    @ [ ("_meta", `Assoc [ ("io.modelcontextprotocol/serverInfo", t.info) ]) ]

(* Requests *)

let discover t =
  Ok
    ([ ("supportedVersions", Revision.supported); capabilities t ]
     @ t.instructions
     @ to_keep Modern ~seconds:seconds_to_keep_lists)

let internal_error = Error (Jsonrpc.error Internal_error "Internal error")

let initialize t watch params =
  match for_caller t watch with
  | None -> internal_error
  | Some t ->
    let* requested = text "protocolVersion" params in
    Ok
      ([ ("protocolVersion", `String (Revision.agree_on ~requested)); capabilities t; ("serverInfo", t.info) ]
       @ t.instructions)

let list era key entries params =
  match List.assoc_opt "cursor" params with
  | Some _ -> invalid "there is no page for this cursor: the first one has everything"
  | None -> Ok ((key, `List entries) :: to_keep era ~seconds:seconds_to_keep_lists)

(* Calls. Functions of the application run in them, also those that find out which
   one is meant and that decode what it gets. So all of it is the work of a call. *)

let refused (error : Jsonrpc.error) = (Call.Refused error.message, Error error)

let ended : Jsonrpc.reply -> Call.outcome * Jsonrpc.reply = function
  | Ok _ as reply -> (Call.Answered, reply)
  | Error error -> refused error

let call_tool t watch name params call =
  match List.find_opt (fun (tool : _ Feature.tool) -> String.equal tool.name name) t.tools with
  | None -> ended (invalid "Unknown tool: %s" name)
  | Some tool -> (
    Watch.found watch (Some tool.name);
    match members "arguments" params with
    | Error error -> refused error
    | Ok arguments ->
      let outcome, result = tool.call arguments call in
      (outcome, Ok result))

let read_resource (era : Revision.era) t watch uri _ call =
  let not_found =
    let code : Jsonrpc.code = match era with Modern -> Invalid_params | Legacy -> Resource_not_found in
    refused (Jsonrpc.error code "Resource not found" ~data:(`Assoc [ ("uri", `String uri) ]))
  in
  let rec read = function
    | [] -> Watch.found watch None; not_found
    | (resource : _ Feature.resource) :: others -> (
      Watch.found watch (Some resource.address);
      match resource.read uri call with
      | Feature.Elsewhere -> read others
      | Nothing -> not_found
      | Document document -> ended (Ok (("contents", `List [ document ]) :: to_keep era ~seconds:0)))
  in
  read (t.resources @ t.templates)

let find_prompt t name = List.find_opt (fun (prompt : _ Feature.prompt) -> String.equal prompt.name name) t.prompts

let get_prompt t watch name params call =
  match find_prompt t name with
  | None -> ended (invalid "Unknown prompt: %s" name)
  | Some prompt ->
    Watch.found watch (Some prompt.name);
    ended
      (let* arguments = Result.bind (members "arguments" params) texts in
       Result.map_error (Jsonrpc.error Invalid_params) (prompt.get arguments call))

(* Completion *)

(* The protocol has a limit for the values in one answer. *)
let most_choices = 100

(* What is known about an argument is what its declaration says: the values of an
   [enum]. *)
let complete_argument t params =
  let* reference = members "ref" params in
  let* argument = members "argument" params in
  let* kind = text "type" reference in
  let* name = text "name" argument in
  let* start = text "value" argument in
  let* arguments =
    match kind with
    | "ref/prompt" ->
      let* prompt = text "name" reference in
      Ok (Option.map (fun (prompt : _ Feature.prompt) -> prompt.choices) (find_prompt t prompt))
    | "ref/resource" ->
      let* uri = text "uri" reference in
      let is_named (template : _ Feature.resource) = String.equal template.address uri in
      Ok (Option.map (fun (template : _ Feature.resource) -> template.choices) (List.find_opt is_named t.templates))
    | _ -> invalid "Unknown kind of reference: %s" kind
  in
  match Option.bind arguments (List.assoc_opt name) with
  | None -> invalid "Unknown argument: %s" name
  | Some choices ->
    let fitting = List.filter (String.starts_with ~prefix:start) choices in
    let total = List.length fitting in
    let values = List.filteri (fun i _ -> i < most_choices) fitting in
    let completion =
      [ ("values", `List (List.map (fun value -> `String value) values));
        ("total", `Int total);
        ("hasMore", `Bool (total > most_choices)) ]
    in
    Ok [ ("completion", `Assoc completion) ]

let answer t watch (era : Revision.era) meth params =
  match for_caller t watch with
  | None -> At_once internal_error
  | Some t -> (
    let completed reply = Result.map (complete t era) reply in
    let at_once reply = At_once (completed reply) in
    let entries (resources : _ Feature.resource list) =
      List.map (fun (resource : _ Feature.resource) -> resource.entry) resources
    in
    (* [run] gets the name or the address that is in the member [key]. *)
    let call key ~otherwise run =
      match Watch.asked watch with
      | None -> At_once (Result.map_error (Watch.refuse watch) (invalid "%s has to be a string" key))
      | Some asked ->
        Work
          (fun ~report ->
            let call = { Call.principal = Watch.principal watch; report } in
            match Watch.attempt watch (fun () -> run t watch asked params call) with
            | None -> completed otherwise
            | Some (outcome, reply) -> Watch.over watch outcome; completed reply)
    in
    match meth, era with
    | "server/discover", Modern -> at_once (discover t)
    | "ping", Legacy -> at_once (Ok [])
    | "tools/list", _ when has t.tools ->
      at_once (list era "tools" (List.map (fun (tool : _ Feature.tool) -> tool.entry) t.tools) params)
    | "tools/call", _ when has t.tools ->
      call "name" call_tool ~otherwise:(Ok (Feature.failed "The tool failed because of an internal error."))
    | "resources/list", _ when has_resources t -> at_once (list era "resources" (entries t.resources) params)
    | "resources/templates/list", _ when has_resources t ->
      at_once (list era "resourceTemplates" (entries t.templates) params)
    | "resources/read", _ when has_resources t -> call "uri" (read_resource era) ~otherwise:internal_error
    | "prompts/list", _ when has t.prompts ->
      at_once (list era "prompts" (List.map (fun (prompt : _ Feature.prompt) -> prompt.entry) t.prompts) params)
    | "prompts/get", _ when has t.prompts -> call "name" get_prompt ~otherwise:internal_error
    | "completion/complete", _ when has t.prompts || has t.templates -> at_once (complete_argument t params)
    | _, (Modern | Legacy) ->
      (* It is a call when the server has no tools at all. *)
      Unknown_method (Watch.refuse watch (Jsonrpc.error Method_not_found ("Unknown method: " ^ meth))))
