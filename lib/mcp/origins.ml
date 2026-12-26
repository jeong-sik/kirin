module Request = Kirin.Request
module Response = Kirin.Response

type t = [ `Loopback | `Only of string list | `Any ]

(* The host of "scheme://host:port", with the port. *)
let authority_of origin =
  match String.split_on_char '/' (String.lowercase_ascii origin) with
  | [ scheme; ""; authority ] when String.ends_with ~suffix:":" scheme -> Some authority
  | _ -> None

(* A page without an origin of its own, such as a file, sends "null". *)
let is_origin text = String.equal text "null" || Option.is_some (authority_of text)

let check : t -> unit = function
  | `Loopback | `Any -> ()
  | `Only allowed ->
    let check origin =
      if not (is_origin origin) then
        invalid_arg (Printf.sprintf "Mcp.routes: %S is not an origin such as https://example.com" origin)
    in
    List.iter check allowed

let loopback_hosts = [ "localhost"; "127.0.0.1"; "[::1]" ]

let is_loopback authority =
  List.exists
    (fun host -> String.equal authority host || String.starts_with ~prefix:(host ^ ":") authority)
    loopback_hosts

let allows (t : t) origin =
  match t with
  | `Any -> true
  | `Loopback -> Option.fold (authority_of origin) ~none:false ~some:is_loopback
  | `Only allowed ->
    let same other = String.equal (String.lowercase_ascii origin) (String.lowercase_ascii other) in
    List.exists same allowed

(* What a page can read besides the body. *)
let readable = "mcp-session-id, www-authenticate"

let guard t handler req =
  let answer =
    match Request.header "origin" req with
    | None -> handler req
    | Some origin when allows t origin ->
      handler req
      |> Response.with_headers
           [ ("access-control-allow-origin", origin); ("access-control-expose-headers", readable) ]
    | Some origin ->
      Kirin.Logger.info "MCP: refused a web page" ~ctx:[ ("origin", `String origin) ];
      Response.json ~status:`Forbidden
        (Jsonrpc.failure None (Jsonrpc.error Invalid_request "This web page may not call the server"))
  in
  if Response.status_code answer = 403 then answer else Response.with_header "vary" "Origin" answer

(* For so many seconds the browser does not ask again. *)
let preflight_is_valid_for = "3600"

let preflight ~methods req =
  let asked =
    match Request.header "access-control-request-headers" req with
    | None -> []
    | Some names -> [ ("access-control-allow-headers", names) ]
  in
  Response.empty `No_content
  |> Response.with_headers
       ([ ("access-control-allow-methods", methods); ("access-control-max-age", preflight_is_valid_for) ]
        @ asked)
