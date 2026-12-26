(* Messages as the clients of both eras of MCP write them, and what comes back. *)

type json = Yojson.Safe.t

let modern = "2026-07-28"
let legacy = "2025-11-25"
let key name = "io.modelcontextprotocol/" ^ name

(* What every request of 2026-07-28 has in its parameters. With a token the
   client wants to know about progress. *)
let meta ?(version = modern) ?token () : string * json =
  let token = match token with None -> [] | Some token -> [ ("progressToken", token) ] in
  ( "_meta",
    `Assoc
      ([ (key "protocolVersion", `String version); (key "clientCapabilities", `Assoc []) ] @ token) )

let message ?id meth (params : (string * json) list) =
  let id = match id with None -> [] | Some id -> [ ("id", id) ] in
  let json : json =
    `Assoc
      ((("jsonrpc", `String "2.0") :: id) @ [ ("method", `String meth); ("params", `Assoc params) ])
  in
  Yojson.Safe.to_string json

let content_type = ("Content-Type", "application/json")

(* What the headers of such a request repeat. *)
let headers ?(version = modern) meth (params : (string * json) list) =
  let name =
    match List.assoc_opt "name" params, List.assoc_opt "uri" params with
    | Some (`String name), _ | None, Some (`String name) -> [ ("Mcp-Name", name) ]
    | _ -> []
  in
  [ content_type; ("MCP-Protocol-Version", version); ("Mcp-Method", meth) ] @ name

let initialize ?(version = legacy) () =
  message ~id:(`Int 0) "initialize"
    [ ("protocolVersion", `String version); ("capabilities", `Assoc []);
      ("clientInfo", `Assoc [ ("name", `String "a client"); ("version", `String "1") ]) ]

let session_headers session =
  [ content_type; ("MCP-Protocol-Version", legacy); ("Mcp-Session-Id", session) ]

let cancelled id = message "notifications/cancelled" [ ("requestId", id) ]
let call name arguments = [ ("name", `String name); ("arguments", `Assoc arguments) ]

(* What is at a path such as "result.tools.0.name", or [`Null]. *)
let at path (json : json) =
  let step (json : json) name : json =
    match json with
    | `Assoc members -> Option.value (List.assoc_opt name members) ~default:`Null
    | `List items ->
      Option.value (Option.bind (int_of_string_opt name) (List.nth_opt items)) ~default:`Null
    | _ -> `Null
  in
  List.fold_left step json (String.split_on_char '.' path)

let json =
  Alcotest.testable
    (fun ppf (json : json) -> Fmt.string ppf (Yojson.Safe.pretty_to_string json))
    Yojson.Safe.equal

(* Objects are the same in any order of their members. *)
let check_json name expected actual =
  Alcotest.check json name (Yojson.Safe.from_string expected) actual

(* The messages of an event stream. *)
let events stream =
  String.split_on_char '\n' stream
  |> List.filter_map (fun line ->
    let prefix = "data: " in
    if String.starts_with ~prefix line then
      let start = String.length prefix in
      Some (Yojson.Safe.from_string (String.sub line start (String.length line - start)))
    else None)
