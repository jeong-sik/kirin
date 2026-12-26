module Origin = Kirin.Origin
module Request = Kirin.Request
module Response = Kirin.Response

type t = [ `Loopback | `Only of string list | `Any ]

(* What a page can read apart from the body. *)
let expose = [ "mcp-session-id"; "retry-after"; "www-authenticate" ]

let refuse page =
  Kirin.Logger.info "MCP: refused a web page" ~ctx:[ ("origin", `String page) ];
  Response.json ~status:`Forbidden
    (Jsonrpc.failure None (Jsonrpc.error Invalid_request "This web page may not call the server"))
  (* A cache may not give it to the pages that can call. *)
  |> Response.add_header "vary" "Origin"

(* There is no exception for a page whose origin is the host of the request: with DNS
   rebinding, that is what the page of somebody else looks like. *)
let guard (t : t) : Kirin.Middleware.t =
  let only may_call handler req =
    match Request.header "origin" req with
    | Some page when not (Option.fold (Origin.parse page) ~none:false ~some:may_call) -> refuse page
    (* There is no list of all pages that may, but this is the one that asks. *)
    | page -> Kirin.cors (`Only (Option.to_list page)) ~expose handler req
  in
  match t with
  | `Any -> Kirin.cors `Any ~expose
  | `Loopback -> only Origin.is_loopback
  | `Only pages ->
    let pages = List.map (Origin.named ~by:"Mcp.routes") pages in
    only (fun origin -> List.exists (Origin.equal origin) pages)
