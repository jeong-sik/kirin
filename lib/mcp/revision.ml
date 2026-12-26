type era = Modern | Legacy

let modern = "2026-07-28"
let newest_legacy = "2025-11-25"
let legacy = [ newest_legacy; "2025-06-18" ]
let supported : Yojson.Safe.t = `List [ `String modern ]
let agree_on ~requested = if List.mem requested legacy then requested else newest_legacy

let version_key = "io.modelcontextprotocol/protocolVersion"
let capabilities_key = "io.modelcontextprotocol/clientCapabilities"

let in_meta key (params : Jsonrpc.params) =
  match List.assoc_opt "_meta" params with
  | Some (`Assoc meta) -> List.assoc_opt key meta
  | Some _ | None -> None

let missing key what = Error (Jsonrpc.error Invalid_params (Printf.sprintf "_meta needs %s, %s" key what))
let is_named params = Option.is_some (in_meta version_key params)

let named params =
  match in_meta version_key params with
  | Some (`String name) -> Ok name
  | Some _ | None -> missing version_key "the revision of the protocol as a string"

let check name params =
  if name <> modern then
    let data = `Assoc [ ("supported", supported); ("requested", `String name) ] in
    Error (Jsonrpc.error Unsupported_version "Unsupported protocol version" ~data)
  else
    match in_meta capabilities_key params with
    | Some (`Assoc _) -> Ok ()
    | Some _ | None -> missing capabilities_key "what the client can do as an object"

let progress_token params = Option.bind (in_meta "progressToken" params) Jsonrpc.id_of
