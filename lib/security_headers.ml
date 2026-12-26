type frames = [ `Same_origin | `Nobody | `Only of string list | `Anybody ]

let name = "Kirin.security_headers"
let policy = "content-security-policy"

let ancestors : frames -> string option = function
  | `Anybody -> None
  | `Same_origin -> Some "frame-ancestors 'self'"
  | `Nobody | `Only [] -> Some "frame-ancestors 'none'"
  | `Only origins ->
    List.iter (fun origin -> ignore (Origin.named ~by:name origin : Origin.t)) origins;
    Some ("frame-ancestors " ^ String.concat " " origins)

let add ?(frames = `Same_origin) ?csp ?https_for =
  Option.iter
    (fun csp ->
      if not (Kirin_http.Field.is_valid (policy, csp)) then
        invalid_arg (name ^ ": csp has a character that no header can have"))
    csp;
  Option.iter
    (fun seconds ->
      if not (seconds >= 0. && seconds < infinity) then
        invalid_arg (name ^ ": https_for has to be 0 or more"))
    https_for;
  let ancestors = Option.to_list (ancestors frames) and csp = Option.to_list csp in
  let https_only = Option.map (Printf.sprintf "max-age=%.0f") https_for in
  let add_missing field values response =
    if Http.Header.mem (Response.headers response) field then response
    else List.fold_left (fun response value -> Response.add_header field value response) response values
  in
  Middleware.on_response (fun req response ->
    let https_only = if Request.scheme req = Some `Http then None else https_only in
    (* A browser would ignore it beside a [frame-ancestors] (CSP level 3, section 6.4.2.2). *)
    let says_who_may_show_it = Http.Header.mem (Response.headers response) "x-frame-options" in
    response
    |> add_missing "x-content-type-options" [ "nosniff" ]
    |> add_missing policy (if says_who_may_show_it then csp else ancestors @ csp)
    |> add_missing "strict-transport-security" (Option.to_list https_only))

(* https://html.spec.whatwg.org/multipage/parsing.html#preprocessing-the-input-stream
   The browser does this before there is a script that it could hash. *)
let with_line_feeds text =
  let changed = Buffer.create (String.length text) in
  String.iteri
    (fun i c ->
      match c with
      | '\r' -> Buffer.add_char changed '\n'
      | '\n' when i > 0 && text.[i - 1] = '\r' -> ()
      | c -> Buffer.add_char changed c)
    text;
  Buffer.contents changed

let script_hash script =
  let hash = Digestif.SHA256.(to_raw_string (digest_string (with_line_feeds script))) in
  "'sha256-" ^ Base64.encode_string hash ^ "'"
