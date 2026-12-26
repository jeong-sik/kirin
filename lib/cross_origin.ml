let changes_nothing req =
  match Request.meth req with
  | `GET | `HEAD | `OPTIONS -> true
  | _ -> false

(* https://github.com/golang/go/blob/master/src/net/http/csrf.go *)
let is_allowed trusted req =
  let origin = Request.header "origin" req in
  let is_trusted text =
    Option.fold (Origin.parse text) ~none:false ~some:(fun origin ->
      List.exists (Origin.equal origin) trusted)
  and names_host text =
    match Origin.parse text, Request.header "host" req with
    | Some origin, Some host -> Origin.names_host origin host
    | Some _, None | None, (Some _ | None) -> false
  in
  Option.fold origin ~none:false ~some:is_trusted
  ||
  match Request.header "sec-fetch-site" req with
  | Some ("same-origin" | "none") -> true
  | Some _ -> false
  | None -> Option.fold origin ~none:true ~some:names_host

let refuse req =
  let field name =
    Option.map (fun value -> (name, `String value)) (Request.header name req)
  in
  Logger.info "Refused, sent by a page of another origin: %s %s"
    (Http.Method.to_string (Request.meth req))
    (Request.path req)
    ~ctx:(List.filter_map field [ "origin"; "sec-fetch-site"; "host" ]);
  Response.text ~status:`Forbidden "A page of another site sent this request"

let trusted_origin text =
  match Origin.parse text with
  | Some origin when not (Origin.equal origin Origin.null) -> origin
  | Some _ | None ->
    invalid_arg
      (Printf.sprintf "Cross_origin.protect: %S does not look like https://example.com" text)

let protect ?(trusted = []) handler =
  let trusted = List.map trusted_origin trusted in
  fun req -> if changes_nothing req || is_allowed trusted req then handler req else refuse req
