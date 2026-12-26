(** Angular SSR Handler

    Kirin HTTP handler integration for Angular Universal. *)

(** {1 Handler Configuration} *)

(** Render mode for handler *)
type mode =
  | SSR              (* Full server-side rendering *)
  | CSR              (* Client-side only (serve index.html) *)
  | Hybrid           (* Route-based SSR/CSR *)
  | Prerender        (* Static pre-rendered pages *)

(** Handler configuration *)
type config = {
  mode: mode;
  dist_path: string;
  index_html: string;
  ssr_engine: Ssr.t option;
  server_routes: Route_def.t list;
  fallback_to_csr: bool;
  cache_control: string option;
}

(** Default configuration *)
let default_config = {
  mode = SSR;
  dist_path = "dist/browser";
  index_html = "index.html";
  ssr_engine = None;
  server_routes = [];
  fallback_to_csr = true;
  cache_control = Some Kirin.Cache_control.(to_string private_no_cache);
}

(** {1 Request Info} *)

(** Request information *)
type request_info = {
  path: string;
  query: (string * string) list;
  headers: (string * string) list;
  method_: string;
  body: string option;
}

(** Create request info *)
let request_info ~path ?(query=[]) ?(headers=[]) ?(method_="GET") ?body () = {
  path;
  query;
  headers;
  method_;
  body;
}

(** {1 Response Types} *)

(** Response type *)
type response = {
  status: int;
  headers: (string * string) list;
  body: string;
}

(** Create HTML response *)
let html_response ?(status=200) ?(headers=[]) body =
  let default_headers = [
    ("Content-Type", "text/html; charset=utf-8");
  ] in
  { status; headers = default_headers @ headers; body }

(** Create redirect response *)
let redirect_response ?(status=302) location =
  { status; headers = [("Location", location)]; body = "" }

(** Create error response *)
let error_response ~status ~message =
  let body = Printf.sprintf {|<!DOCTYPE html>
<html>
<head><title>Error %d</title></head>
<body>
<h1>Error %d</h1>
<p>%s</p>
</body>
</html>|} status status message in
  { status; headers = [("Content-Type", "text/html; charset=utf-8")]; body }

(** {1 Route Matching} *)

(** Check if route matches path *)
let route_matches route path =
  (* Simple path matching - in real impl would use proper router *)
  route.Route_def.path = path ||
  (route.Route_def.path = "**") ||
  (String.length route.Route_def.path > 0 &&
   route.Route_def.path.[String.length route.Route_def.path - 1] = '*' &&
   String.sub route.Route_def.path 0 (String.length route.Route_def.path - 1) =
   String.sub path 0 (min (String.length path) (String.length route.Route_def.path - 1)))

(** Find matching route *)
let find_route routes path =
  List.find_opt (fun r -> route_matches r path) routes

(** Get render mode for path *)
let get_render_mode config path =
  match find_route config.server_routes path with
  | Some route -> route.Route_def.render_mode
  | None -> Route_def.Server  (* Default to SSR *)

(** {1 Static File Handling} *)

(** Check if path is static asset *)
let is_static_asset path =
  let ext = Filename.extension path in
  List.mem ext [".js"; ".css"; ".png"; ".jpg"; ".jpeg"; ".gif"; ".svg"; ".ico"; ".woff"; ".woff2"; ".ttf"; ".eot"; ".map"]

(* What [Kirin.Static] says about the file that the path names, [None] if there is none. *)
let file_in directory (request : request_info) =
  let files = Kirin.Static.live ~at:"/" directory in
  (* A 412 and a 416 need their text now, because there is no server that writes it. *)
  let with_text _ status problem = Kirin.text (Kirin.Problem.title ~status problem) in
  let ask = Kirin.on_problem with_text @@ Kirin.static files (fun _ -> Kirin.not_found ()) in
  let meth = Http.Method.of_string request.method_ in
  match Kirin.Request.make ~headers:request.headers meth request.path with
  (* The server refuses such a path. *)
  | exception Invalid_argument _ -> None
  | req ->
    let answer = ask req in
    let status = Kirin.Response.status_code answer in
    (* [Static] itself never says that. *)
    if status = 404 then None
    else
      Some
        {
          status;
          headers = Http.Header.to_list (Kirin.Response.headers answer);
          body = Kirin.Response.body_to_string answer;
        }

let serve_static config request = file_in config.dist_path request

(** {1 Handler Logic} *)

(** Handle SSR request *)
let handle_ssr config request =
  match config.ssr_engine with
  | None ->
    if config.fallback_to_csr then
      (* Fallback to CSR *)
      let index_path = Filename.concat config.dist_path config.index_html in
      if Kirin.Fs_compat.file_exists index_path then
        let content = Kirin.Fs_compat.load index_path in
        html_response content
      else
        error_response ~status:500 ~message:"SSR engine not configured and index.html not found"
    else
      error_response ~status:500 ~message:"SSR engine not configured"
  | Some engine ->
    match Ssr.render engine ~url:request.path ~headers:request.headers () with
    | Ok html ->
      let headers = match config.cache_control with
        | Some cc -> [("Cache-Control", cc)]
        | None -> []
      in
      html_response ~headers html
    | Error msg ->
      if config.fallback_to_csr then
        let index_path = Filename.concat config.dist_path config.index_html in
        if Kirin.Fs_compat.file_exists index_path then
          let content = Kirin.Fs_compat.load index_path in
          html_response content
        else
          error_response ~status:500 ~message:msg
      else
        error_response ~status:500 ~message:msg

(** Handle CSR request *)
let handle_csr config =
  let index_path = Filename.concat config.dist_path config.index_html in
  if Kirin.Fs_compat.file_exists index_path then
    let content = Kirin.Fs_compat.load index_path in
    html_response content
  else
    error_response ~status:404 ~message:"index.html not found"

(** Handle prerendered request *)
let handle_prerender config request =
  let path = if request.path = "/" then "/index" else request.path in
  match serve_static config { request with path = path ^ ".html" } with
  | Some page -> page
  (* Fallback to SSR or CSR *)
  | None -> handle_ssr config request

(** Main request handler *)
let handle ~config ~request () =
  match config.mode with
  | CSR -> handle_csr config
  | Prerender -> handle_prerender config request
  | SSR -> handle_ssr config request
  | Hybrid ->
    match get_render_mode config request.path with
    | Route_def.Client -> handle_csr config
    | Route_def.Server -> handle_ssr config request
    | Route_def.Prerender -> handle_prerender config request

(** Catch-all handler with static file support *)
let catch_all_handler config request =
  if is_static_asset request.path then
    match serve_static config request with
    | Some response -> response
    | None -> error_response ~status:404 ~message:"File not found"
  else
    handle ~config ~request ()

(** {1 Serialization} *)

(** Mode to string *)
let mode_to_string = function
  | SSR -> "ssr"
  | CSR -> "csr"
  | Hybrid -> "hybrid"
  | Prerender -> "prerender"

(** Config to JSON *)
let config_to_json config =
  `Assoc [
    ("mode", `String (mode_to_string config.mode));
    ("distPath", `String config.dist_path);
    ("indexHtml", `String config.index_html);
    ("fallbackToCsr", `Bool config.fallback_to_csr);
  ]
