(* Vary is for the cache of the browser. Others know a response by its address only. *)
let depends_on_request response =
  Kirin.add_header "vary" Request.vary response
  |> Kirin.Cache_control.(set private_no_cache)

let respond ?status ~layout part req =
  depends_on_request
    (if Request.wants_fragment req then Kirin.fragment ?status part
     else Kirin.page ?status (layout part))

(* {1 Another place} *)

let location = "location"

(* On the way back htmx does not look at the fields of an answer. It puts the content into the
   page, and here there is none. *)
let can_send_away req = Request.is_htmx req && not (Request.is_history_restore req)

(* The fields of [response], without its content, and an address for the browser to go to. htmx
   does what a script would do with it. So a [javascript:] in it would run, which never happens
   in a redirect. *)
let send_away address (response : Kirin.Response.t) =
  let headers = Http.Header.remove response.headers location in
  ({ status = `No_content; headers; body = String "" } : Kirin.Response.t)
  |> Kirin.set_header "HX-Redirect" Kirin.Url.(ascii (block_script address))
  |> depends_on_request

let redirect address req =
  let usual = Kirin.redirect (Kirin.Url.block_script address) in
  if can_send_away req then send_away address usual else depends_on_request usual

(* {1 What is no HTML} *)

let is_get req = Kirin.Request.meth req = `GET

(* 2 for a success, and 3 for a redirect. *)
let class_of response = Kirin.Response.status_code response / 100
let is_success response = class_of response = 2
let is_redirect response = class_of response = 3

(* What the value of a field has in front of its parameters, and what follows. *)
let main_and_parameters value =
  let stop = Option.value (String.index_opt value ';') ~default:(String.length value) in
  ( String.lowercase_ascii (String.trim (String.sub value 0 stop)),
    String.sub value stop (String.length value - stop) )

let content_type response =
  Option.fold (Kirin.Response.header "content-type" response) ~none:("", "")
    ~some:main_and_parameters

let is_html response = fst (content_type response) = "text/html"

let is_json response =
  let name = fst (content_type response) in
  name = "application/json" || String.ends_with ~suffix:"+json" name

(* Everything but [inline] is one (RFC 6266, 4.2). *)
let is_download response =
  Option.fold (Kirin.Response.header "content-disposition" response) ~none:false
    ~some:(fun value -> fst (main_and_parameters value) <> "inline")

(* A download may say that it is HTML, too. *)
let belongs_into_a_page response = is_html response && not (is_download response)

(* With one of these fields htmx does something else than to show the answer. *)
let sends_htmx_away response =
  List.exists
    (fun name -> Option.is_some (Kirin.Response.header name response))
    [ "HX-Location"; "HX-Redirect"; "HX-Refresh" ]

(* Whether htmx would put [response] into the page, and read it as what it is not. *)
let is_misread req (response : Kirin.Response.t) =
  match response.body with
  (* The server writes this one, as HTML or as JSON without tags. *)
  | Problem _ -> false
  | Upgrade _ -> false
  (* An empty file is a file, too. *)
  | String "" when not (is_download response) -> false
  | String _ | Stream _ ->
    (not (belongs_into_a_page response))
    && not (sends_htmx_away response && can_send_away req)

(* The three are in strings only, where JSON has another way to write them. So this is the same
   JSON, and a text for whoever reads it as HTML. *)
let without_tags json =
  let written = Buffer.create (String.length json) in
  String.iter
    (function
      | '<' -> Buffer.add_string written {|\u003c|}
      | '>' -> Buffer.add_string written {|\u003e|}
      | '&' -> Buffer.add_string written {|\u0026|}
      | c -> Buffer.add_char written c)
    json;
  Buffer.contents written

(* These were about the bytes as they were before. *)
let about_the_bytes =
  [ "etag"; "last-modified"; "accept-ranges"; "content-length"; "content-digest"; "repr-digest" ]

(* [write] looks at each byte alone, so it does not matter where the pieces of a stream end. *)
let rewrite write (response : Kirin.Response.t) =
  let body : Kirin.Response.body =
    match response.body with
    | String text -> String (write text)
    | Stream { write = produce; length = _ } ->
      let write_pieces (out : Kirin.Response.streamed) =
        produce { out with send = (fun piece -> out.send (write piece)) }
      in
      Stream { length = None; write = write_pieces }
    | (Problem _ | Upgrade _) as body -> body
  in
  let headers = List.fold_left Http.Header.remove response.headers about_the_bytes in
  { response with body; headers }

(* HTML that shows the answer, or the same JSON. The status stays. *)
let as_text response =
  if is_json response then rewrite without_tags response
  else
    let charset = snd (content_type response) in
    Kirin.set_header "content-type" ("text/html" ^ charset)
      (rewrite Kirin.Template.html_escape response)

(* {2 What the browser loads by itself} *)

(* The address of [req], if the browser takes it for a path of this site. With two slashes in
   front it would be another host. *)
let own_address req =
  let { Kirin_http.Target.path; query; segments = _ } = Kirin.Request.target req in
  let address = path ^ Option.fold query ~none:"" ~some:(fun query -> "?" ^ query) in
  if Kirin.Response.is_local address then Some address else None

(* Where to find a download, and what a boosted link or form leads to. These have to do what
   they do without htmx. *)
let address_for_the_browser req response =
  let is_for_the_browser = Request.is_boosted req || is_download response in
  if is_for_the_browser && is_get req && is_success response && can_send_away req then
    own_address req
  else None

let has_scheme address =
  match String.index_opt address ':' with
  | None -> false
  | Some colon ->
    let before = String.sub address 0 colon in
    not (String.exists (function '/' | '?' | '#' -> true | _ -> false) before)

(* Whether [address] is surely one of this site, whoever reads it. *)
let stays_here req address =
  let is_relative = Kirin.Response.is_local ("/" ^ address) && not (has_scheme address) in
  let names host =
    List.exists
      (fun scheme -> String.starts_with ~prefix:(scheme ^ "://" ^ host ^ "/") address)
      [ "https"; "http" ]
  in
  Kirin.Response.is_local address || is_relative
  || Option.fold (Kirin.Request.host req) ~none:false ~some:names

(* Where a redirect leads to, if htmx would get the page of another site from there. *)
let other_site req response =
  match Kirin.Response.header location response with
  | Some address when is_redirect response && can_send_away req && not (stays_here req address) ->
    Some address
  | Some _ | None -> None

(* {2 The answer} *)

(* The request for the handler. A browser asks for htmx with the tag of what it has in its
   cache, and after a 304 it gives htmx that: a text or a download, and nobody here would see it.
   What is compressed cannot be read here either. *)
let in_full req =
  let conditions = if is_get req then [ "if-none-match"; "if-modified-since" ] else [] in
  let headers = List.fold_left Http.Header.remove (Kirin.Request.headers req) conditions in
  Kirin.Request.with_headers (Http.Header.replace headers "accept-encoding" "identity") req

let for_htmx req response =
  match other_site req response with
  | Some address -> send_away address response
  | None when not (is_misread req response) -> response
  | None ->
    (match address_for_the_browser req response with
     (* The next answer has the fields of this one. A cookie shall not come twice. *)
     | Some address -> send_away address (Kirin.empty `No_content)
     | None -> depends_on_request (as_text response))

let only_html handler req =
  if Request.is_htmx req || Request.is_history_restore req then for_htmx req (handler (in_full req))
  else
    let response = handler req in
    if belongs_into_a_page response then response
    else Kirin.add_header "vary" Request.vary response
