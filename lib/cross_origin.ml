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
    match Origin.parse text, Request.host req with
    | Some origin, Some host -> Origin.names_host origin host
    | Some _, None -> true
    | None, (Some _ | None) -> false
  in
  Option.fold origin ~none:false ~some:is_trusted
  ||
  match Request.header "sec-fetch-site" req with
  | Some ("same-origin" | "none") -> true
  | Some _ -> false
  | None -> Option.fold origin ~none:true ~some:names_host

let refuse req =
  let field (name, value) = Option.map (fun value -> (name, `String value)) value in
  Logger.info "Refused, sent by a page of another origin: %s"
    (Failures.line_of_request req)
    ~ctx:
      (List.filter_map field
         [
           ("origin", Request.header "origin" req);
           ("sec-fetch-site", Request.header "sec-fetch-site" req);
           ("host", Request.host req);
         ]);
  Response.problem `Forbidden ~detail:"A page of another site sent this request."

let protect ?(trusted = []) handler =
  let trusted = List.map (Origin.named ~by:"Cross_origin.protect") trusted in
  fun req -> if changes_nothing req || is_allowed trusted req then handler req else refuse req
