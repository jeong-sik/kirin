module Request = Kirin.Request
module Response = Kirin.Response

type denial = Unauthenticated | Insufficient_scope of string list | Answer of Response.t
type oauth = { resource : string; authorization_servers : string list; scopes : string list }

type protection = {
  pattern : string;  (* where the document is: the path with the characters, not their codes *)
  address : string;  (* the same place as a URL *)
  document : Yojson.Safe.t;
  scopes : string list;
}

type 'p t = {
  principal : Request.t -> ('p, denial) result;
  id : 'p -> string;
  protection : protection option;
}

(* The scopes in some texts. Each has one, or several with spaces between them, as
   the parameter [scope] of a token does. These characters need no quoting
   (RFC 6749 §3.3). *)
let scopes_in texts =
  let is_allowed c = c > ' ' && c < '\127' && c <> '"' && c <> '\\' in
  let check scope =
    if not (String.for_all is_allowed scope) then
      invalid_arg (Printf.sprintf "Mcp.access: %S is not a scope" scope)
  in
  let scopes = List.filter (( <> ) "") (List.concat_map (String.split_on_char ' ') texts) in
  List.iter check scopes;
  scopes

(* The URL of a server needs a scheme and a host, and has no fragment. *)
let target_of url =
  match Kirin_http.Target.parse url with
  | Ok (Some _, target) -> target
  | Ok (None, _) | Error _ -> invalid_arg (Printf.sprintf "Mcp.access: %S is not the URL of a server" url)

(* RFC 8414 §2 *)
let check_authorization_server url =
  if Option.is_some (target_of url).query then
    invalid_arg (Printf.sprintf "Mcp.access: %S has a query, and an authorization server has none" url)

(* RFC 9728 §3.1: the path of the resource comes last. *)
let well_known = "/.well-known/oauth-protected-resource"

let protection_of { resource; authorization_servers; scopes } =
  let target = target_of resource in
  if authorization_servers = [] then invalid_arg "Mcp.access: there is no authorization server";
  List.iter check_authorization_server authorization_servers;
  let scopes = scopes_in scopes in
  let address =
    let path = if target.path = "/" then well_known else well_known ^ target.path in
    Uri.to_string (Uri.with_path (Uri.of_string resource) path)
  in
  let strings texts : Yojson.Safe.t = `List (List.map (fun text -> `String text) texts) in
  let document : Yojson.Safe.t =
    `Assoc
      ([ ("resource", `String resource);
         ("authorization_servers", strings authorization_servers);
         ("bearer_methods_supported", strings [ "header" ]) ]
       @ if scopes = [] then [] else [ ("scopes_supported", strings scopes) ])
  in
  { pattern = String.concat "/" (well_known :: target.segments); address; document; scopes }

let anyone = { principal = (fun _ -> Ok ()); id = (fun () -> ""); protection = None }
let make ?oauth ~id principal = { principal; id; protection = Option.map protection_of oauth }
let id t = t.id
let metadata t = Option.map (fun { pattern; document; _ } -> (pattern, document)) t.protection

(* What a client can do about it: ask for a token, at the place that the metadata names. *)
let challenge t ~status message error scopes =
  let parameters =
    error
    @ (if scopes = [] then [] else [ ("scope", String.concat " " scopes) ])
    @ Option.fold t.protection ~none:[] ~some:(fun { address; _ } -> [ ("resource_metadata", address) ])
  in
  let written = List.map (fun (name, value) -> Printf.sprintf "%s=\"%s\"" name value) parameters in
  Response.json ~status (Jsonrpc.failure None (Jsonrpc.error Invalid_request message))
  |> Response.with_header "www-authenticate" (String.trim ("Bearer " ^ String.concat ", " written))

let refuse t req = function
  | Answer response -> response
  | Insufficient_scope scopes ->
    challenge t ~status:`Forbidden "Forbidden" [ ("error", "insufficient_scope") ] (scopes_in scopes)
  | Unauthenticated ->
    (* There is no error to a request that has not tried (RFC 6750 §3.1). *)
    let has_tried = Option.is_some (Request.header "authorization" req) in
    let error = if has_tried then [ ("error", "invalid_token") ] else [] in
    let scopes = Option.fold t.protection ~none:[] ~some:(fun protection -> protection.scopes) in
    challenge t ~status:`Unauthorized "Unauthorized" error scopes

let check t req = Result.map_error (refuse t req) (t.principal req)
