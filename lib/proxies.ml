module Field = Kirin_http.Field
module Target = Kirin_http.Target

(* Some proxies add the port: "192.0.2.1:4711", "[2001:db8::1]:4711". *)
let without_port entry =
  match String.index_opt entry ']', String.index_opt entry ':' with
  | Some close, _ -> String.sub entry 1 (close - 1)
  | None, Some colon -> String.sub entry 0 colon
  | None, None -> entry

let address entry =
  match Ip.parse entry with
  | Some _ as ip -> ip
  | None when Target.is_authority entry -> Ip.parse (without_port entry)
  | None -> None

(* Each proxy has written down who asked it, the last one first in [entries]. So an
   entry is worth as much as the one before it. *)
let rec farthest ~is_proxy known entries =
  match entries with
  | entry :: further when is_proxy known -> (
      match address entry with
      | Some ip -> farthest ~is_proxy (Some ip) further
      | None -> known)
  | _ :: _ | [] -> known

(* Some proxies write the scheme of a WebSocket. *)
let scheme_of = function
  | "https" | "wss" -> Some `Https
  | "http" | "ws" -> Some `Http
  | _ -> None

let trust ?(client = "x-forwarded-for") ?(scheme = "x-forwarded-proto") ?host ranges =
  let ranges = List.map Ip.range ranges in
  let is_proxy = function
    | Some ip -> Ip.is_in ranges ip
    | None -> true  (* a Unix socket *)
  in
  fun handler req ->
    let peer = Ip.of_peer (Request.peer req) in
    if not (is_proxy peer) then handler req
    else
      let last_first name = List.rev (Field.members (Request.headers req) name) in
      let last name = List.nth_opt (last_first name) 0 in
      let host = Option.bind host last in
      handler
        (Request.sent_by req
           ?client:(farthest ~is_proxy peer (last_first client))
           ?scheme:(Option.bind (last scheme) scheme_of)
           ?host:(if Option.fold host ~none:false ~some:Target.is_authority then host else None))

let canonical ?(from = []) site =
  let refuse text why = invalid_arg (Printf.sprintf "Kirin.canonical: %S %s" text why) in
  let origin_of text =
    match Origin.parse text with
    | Some origin when not (Origin.equal origin Origin.null) -> origin
    | Some _ | None -> refuse text "does not look like https://example.com"
  in
  let origin = origin_of site in
  let other host =
    if Origin.names_host origin host then refuse host "would be sent to itself"
    else origin_of ("https://" ^ host)
  in
  let others = List.map other from in
  let has_https = String.starts_with ~prefix:"https:" (String.lowercase_ascii site) in
  let is_elsewhere req host =
    List.exists (fun other -> Origin.names_host other host) others
    || (has_https && Request.scheme req = Some `Http && Origin.names_host origin host)
  in
  fun handler req ->
    if not (Option.fold (Request.host req) ~none:false ~some:(is_elsewhere req)) then handler req
    else
      let { Target.path; query; segments = _ } = Request.target req in
      let query = Option.fold query ~none:"" ~some:(fun query -> "?" ^ query) in
      Response.redirect ~status:`Permanent_redirect (site ^ path ^ query)
