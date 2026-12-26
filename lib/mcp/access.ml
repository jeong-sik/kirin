module Request = Kirin.Request
module Response = Kirin.Response

type denial = Unauthenticated | Insufficient_scope of string list
type oauth = { resource : string; authorization_servers : string list; scopes : string list }

type protection = {
  path : string;
  address : string;  (* the same place as an absolute URL *)
  document : Yojson.Safe.t;
  scopes : string list;
}

type 'p t = {
  principal : Request.t -> ('p, denial) result;
  id : 'p -> string;
  protection : protection option;
}

(* Characters that need no quoting (RFC 6749 §3.3). *)
let check_scopes scopes =
  let is_allowed c = c > ' ' && c < '\127' && c <> '"' && c <> '\\' in
  let check scope =
    if scope = "" || not (String.for_all is_allowed scope) then
      invalid_arg (Printf.sprintf "Mcp.access: %S is not a scope" scope)
  in
  List.iter check scopes

(* RFC 9728 §3.1: the path of the resource comes last. *)
let well_known = "/.well-known/oauth-protected-resource"

let protection_of { resource; authorization_servers; scopes } =
  let uri = Uri.of_string resource in
  (match Uri.scheme uri, Uri.host uri, Uri.fragment uri with
   | Some ("https" | "http"), Some _, None -> ()
   | _, _, _ -> invalid_arg (Printf.sprintf "Mcp.access: %S is not the URL of a server" resource));
  if authorization_servers = [] then invalid_arg "Mcp.access: there is no authorization server";
  check_scopes scopes;
  let path = match Uri.path uri with "/" -> well_known | path -> well_known ^ path in
  let strings texts : Yojson.Safe.t = `List (List.map (fun text -> `String text) texts) in
  let document : Yojson.Safe.t =
    `Assoc
      ([ ("resource", `String resource);
         ("authorization_servers", strings authorization_servers);
         ("bearer_methods_supported", strings [ "header" ]) ]
       @ if scopes = [] then [] else [ ("scopes_supported", strings scopes) ])
  in
  { path; address = Uri.to_string (Uri.with_path uri path); document; scopes }

let anyone = { principal = (fun _ -> Ok ()); id = (fun () -> ""); protection = None }
let make ?oauth ~id principal = { principal; id; protection = Option.map protection_of oauth }
let id t principal = ignore (t.id principal); ""
let metadata t = Option.map (fun { path; document; _ } -> (path, document)) t.protection

let refuse t req denial =
  let status, message, error, scopes =
    match denial with
    | Insufficient_scope scopes ->
      check_scopes scopes;
      (`Unauthorized, "Forbidden", [ ("error", "insufficient_scope") ], scopes)
    | Unauthenticated ->
      (* There is no error to a request that has not tried (RFC 6750 §3.1). *)
      let has_tried = Option.is_some (Request.header "authorization" req) in
      let scopes = Option.fold t.protection ~none:[] ~some:(fun protection -> protection.scopes) in
      (`Unauthorized, "Unauthorized", (if has_tried then [ ("error", "invalid_token") ] else []), scopes)
  in
  let parameters =
    error
    @ (if scopes = [] then [] else [ ("scope", String.concat " " scopes) ])
    @ Option.fold t.protection ~none:[] ~some:(fun { address; _ } -> [ ("resource_metadata", address) ])
  in
  let written = List.map (fun (name, value) -> Printf.sprintf "%s=\"%s\"" name value) parameters in
  Response.json ~status (Jsonrpc.failure None (Jsonrpc.error Invalid_request message))
  |> Response.with_header "www-authenticate" (String.trim ("Bearer " ^ String.concat ", " written))

let check t req = Result.map_error (refuse t req) (t.principal req)
