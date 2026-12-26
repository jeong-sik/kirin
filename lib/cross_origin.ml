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
    | Some _, None | None, (Some _ | None) -> false
  in
  Option.fold origin ~none:false ~some:is_trusted
  ||
  match Request.header "sec-fetch-site" req with
  | Some ("same-origin" | "none") -> true
  | Some _ -> false
  | None -> Option.fold origin ~none:true ~some:names_host

let refuse req =
  let why = "A page of another site sent this request" in
  let said =
    [
      ("origin", Request.header "origin" req);
      ("sec-fetch-site", Request.header "sec-fetch-site" req);
      ("host", Request.host req);
    ]
    |> List.filter_map (fun (name, value) -> Option.map (Printf.sprintf "%s: %s" name) value)
    |> String.concat ", "
  in
  Exchange.refused (Exchange.current ()) (Printf.sprintf "%s (%s)" why said);
  Response.problem `Forbidden ~detail:(why ^ ".")

let protect ?(trusted = []) handler =
  let trusted = List.map (Origin.named ~by:"Cross_origin.protect") trusted in
  fun req -> if changes_nothing req || is_allowed trusted req then handler req else refuse req
