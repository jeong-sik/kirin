type origins = [ `Only of string list | `Any ]

let name = "Kirin.cors"
let allow_origin = "access-control-allow-origin"
let two_hours = 7200.

(* https://fetch.spec.whatwg.org/#cors-preflight-request
   What a page wants to send, already as the permission to do it. *)
let asked_for req =
  match Request.meth req, Request.header "access-control-request-method" req with
  | `OPTIONS, Some meth ->
    let fields =
      match Request.header "access-control-request-headers" req with
      | Some fields -> [ ("access-control-allow-headers", fields) ]
      | None -> []
    in
    Some (("access-control-allow-methods", meth) :: fields)
  | _, (Some _ | None) -> None

(* The response is one that its page wanted to read, and cannot. *)
let is_kept_from_page req response =
  Request.header "sec-fetch-mode" req = Some "cors"
  && Request.header "sec-fetch-site" req <> Some "same-origin"
  && Response.header allow_origin response = None

let log_if_kept_from_page req response =
  if is_kept_from_page req response then
    Logger.info "A page of another origin may not read the response: %s"
      (Failures.line_of_request req)
      ~ctx:
        (Option.fold (Request.header "origin" req) ~none:[] ~some:(fun origin ->
           [ ("origin", `String origin) ]))

let allow ?(credentials = false) ?(expose = []) ?(max_age = two_hours) (origins : origins) =
  let refuse why = invalid_arg (name ^ ": " ^ why) in
  if not (List.for_all Kirin_http.Field.is_token expose) then
    refuse "one of expose is no name of a header field";
  if not (max_age >= 0. && max_age < infinity) then refuse "max_age has to be 0 or more";
  let allowed =
    match origins with
    | `Only origins -> Some (List.map (Origin.named ~by:name) origins)
    | `Any when credentials -> refuse "with credentials, the origins have to be named"
    | `Any -> None
  in
  let is_among allowed text =
    match Origin.parse text with
    | Some origin -> List.exists (Origin.equal origin) allowed
    | None -> false
  in
  (* What the browser compares with the origin of its page. When all pages may read a
     response, it says so also to a request without a page, because a cache may keep
     it for a page. *)
  let permission req =
    match allowed, Request.header "origin" req with
    | None, (Some _ | None) -> Some "*"
    | Some allowed, Some origin when is_among allowed origin -> Some origin
    | Some _, (Some _ | None) -> None
  in
  let with_credentials =
    if credentials then [ ("access-control-allow-credentials", "true") ] else []
  in
  let to_question =
    ("access-control-max-age", Printf.sprintf "%.0f" max_age) :: with_credentials
  and to_request =
    if expose = [] then with_credentials
    else ("access-control-expose-headers", String.concat ", " expose) :: with_credentials
  in
  let set_all fields response =
    List.fold_left
      (fun response (name, value) -> Response.set_header name value response)
      response fields
  in
  fun handler req ->
    let respond, change =
      match permission req, asked_for req with
      | None, (Some _ | None) ->
        (handler, fun response -> log_if_kept_from_page req response; response)
      | Some origin, None -> (handler, set_all ((allow_origin, origin) :: to_request))
      | Some origin, Some permissions ->
        ( (fun _ -> Response.empty `No_content),
          set_all ((allow_origin, origin) :: permissions @ to_question) )
    in
    let change _ response =
      let response = change response in
      (* On all of them, for the same reason. *)
      if Option.is_some allowed then Response.add_header "vary" "Origin" response else response
    in
    Middleware.on_response change respond req
