type 'p t = {
  info : Yojson.Safe.t;
  instructions : Content.members;  (* none, or one *)
  tools : 'p Feature.tool list;
  resources : 'p Feature.resource list;
  templates : 'p Feature.resource list;
  prompts : 'p Feature.prompt list;
}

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
  t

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

type 'p answer =
  | Unknown_method
  | At_once of Jsonrpc.reply
  | Work of ('p Call.t -> Jsonrpc.reply)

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

(* A server has the same lists as long as it runs. After a restart with other
   tools, clients find out within this time. *)
let seconds_to_keep_lists = 60

(* What the client may do with a result later: 2026-07-28 wants it for lists and
   for resources. A list can say much about an application, so nobody passes it
   on to other users. *)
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
    ([ ("supportedVersions", `List [ `String Revision.modern ]); capabilities t ]
     @ t.instructions
     @ to_keep Modern ~seconds:seconds_to_keep_lists)

let initialize t params =
  let* requested = text "protocolVersion" params in
  Ok
    ([ ("protocolVersion", `String (Revision.agree_on ~requested)); capabilities t; ("serverInfo", t.info) ]
     @ t.instructions)

let list era key entries params =
  match List.assoc_opt "cursor" params with
  | Some _ -> invalid "there is no page for this cursor: the first one has everything"
  | None -> Ok ((key, `List entries) :: to_keep era ~seconds:seconds_to_keep_lists)

(* [fn ()], or [otherwise] when that raises. *)
let guard ~what ~otherwise fn =
  match fn () with
  | result -> result
  | exception exn ->
    let backtrace = Printexc.get_raw_backtrace () in
    (* It also comes out of other work that [fn] has waited for. *)
    (match exn with Eio.Cancel.Cancelled _ -> Eio.Fiber.check () | _ -> ());
    Kirin.Logger.error "MCP: %s failed: %s\n%s" what (Printexc.to_string exn)
      (Printexc.raw_backtrace_to_string backtrace);
    otherwise

let internal_error = Error (Jsonrpc.error Internal_error "Internal error")

let call_tool t params =
  let* name = text "name" params in
  let* arguments = members "arguments" params in
  match List.find_opt (fun (tool : _ Feature.tool) -> String.equal tool.name name) t.tools with
  | None -> invalid "Unknown tool: %s" name
  | Some tool ->
    Ok
      (fun call ->
        guard ~what:("the tool " ^ name) (fun () -> Ok (tool.call arguments call))
          ~otherwise:(Ok (Feature.failed "The tool failed because of an internal error.")))

let read_resource t (era : Revision.era) params =
  let* uri = text "uri" params in
  let not_found =
    let code : Jsonrpc.code = match era with Modern -> Invalid_params | Legacy -> Resource_not_found in
    Error (Jsonrpc.error code "Resource not found" ~data:(`Assoc [ ("uri", `String uri) ]))
  in
  let found (resource : _ Feature.resource) =
    Option.map (fun read -> (resource.address, read)) (resource.find uri)
  in
  match List.find_map found (t.resources @ t.templates) with
  | None -> not_found
  | Some (address, read) ->
    Ok
      (fun call ->
        guard ~what:("the resource " ^ address) ~otherwise:internal_error (fun () ->
          match read call with
          | None -> not_found
          | Some document -> Ok (("contents", `List [ document ]) :: to_keep era ~seconds:0)))

let find_prompt t name = List.find_opt (fun (prompt : _ Feature.prompt) -> String.equal prompt.name name) t.prompts

let get_prompt t params =
  let* name = text "name" params in
  let* arguments = Result.bind (members "arguments" params) texts in
  match find_prompt t name with
  | None -> invalid "Unknown prompt: %s" name
  | Some prompt ->
    (match prompt.get arguments with
     | Error why -> invalid "Invalid arguments: %s" why
     | Ok build ->
       Ok (fun call -> guard ~what:("the prompt " ^ name) ~otherwise:internal_error (fun () -> Ok (build call))))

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

let answer t (era : Revision.era) meth params =
  let at_once reply = At_once (Result.map (complete t era) reply) in
  let work = function
    | Error error -> At_once (Error error)
    | Ok run -> Work (fun call -> Result.map (complete t era) (run call))
  in
  let entries (resources : _ Feature.resource list) =
    List.map (fun (resource : _ Feature.resource) -> resource.entry) resources
  in
  match meth, era with
  | "server/discover", Modern -> at_once (discover t)
  | "ping", Legacy -> at_once (Ok [])
  | "tools/list", _ when has t.tools ->
    at_once (list era "tools" (List.map (fun (tool : _ Feature.tool) -> tool.entry) t.tools) params)
  | "tools/call", _ when has t.tools -> work (call_tool t params)
  | "resources/list", _ when has_resources t -> at_once (list era "resources" (entries t.resources) params)
  | "resources/templates/list", _ when has_resources t ->
    at_once (list era "resourceTemplates" (entries t.templates) params)
  | "resources/read", _ when has_resources t -> work (read_resource t era params)
  | "prompts/list", _ when has t.prompts ->
    at_once (list era "prompts" (List.map (fun (prompt : _ Feature.prompt) -> prompt.entry) t.prompts) params)
  | "prompts/get", _ when has t.prompts -> work (get_prompt t params)
  | "completion/complete", _ when has t.prompts || has t.templates -> at_once (complete_argument t params)
  | _, (Modern | Legacy) -> Unknown_method
