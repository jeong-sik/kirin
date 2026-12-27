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
   entry is worth as much as the one before it. With who it is comes the place of its
   entry, 0 for the connection itself. *)
let rec farthest ~is_proxy ~place known entries =
  match entries with
  | entry :: further when is_proxy known -> (
      match address entry with
      | Some ip -> farthest ~is_proxy ~place:(place + 1) (Some ip) further
      | None -> (known, place))
  | _ :: _ | [] -> (known, place)

(* What the same proxy has written into another field stands at the same place. With
   fewer entries, a proxy has passed on what it got, and the first one is the farthest. *)
let rec at place = function
  | [] -> None
  | [ entry ] -> Some entry
  | entry :: further -> if place <= 1 then Some entry else at (place - 1) further

(* Some proxies write the scheme of a WebSocket. *)
let scheme_of = function
  | "https" | "wss" -> Some `Https
  | "http" | "ws" -> Some `Http
  | _ -> None

let trust ?(client = "X-Forwarded-For") ?(scheme = "X-Forwarded-Proto") ?host ?id ranges =
  let check field =
    if not (Field.is_token field) then
      invalid_arg (Printf.sprintf "Kirin.behind_proxies: %S is no name of a header field" field)
  in
  List.iter check (client :: scheme :: List.filter_map Fun.id [ host; id ]);
  let ranges = List.map Ip.range ranges in
  let is_proxy = function
    | Some ip -> Ip.is_in ranges ip
    | None -> true  (* a Unix socket *)
  in
  let has_warned = Atomic.make false in
  let warn_once_about ip =
    if not (Atomic.exchange has_warned true) then
      Logger.warn
        "A request from %s has %s, and Kirin.behind_proxies does not name this address. If it is one \
         of your proxies, name it: until then, all of its clients count as one. This is logged once."
        (Ip.to_string ip) client
  in
  fun handler req ->
    match Ip.of_peer (Request.peer req) with
    | Some ip when not (is_proxy (Some ip)) ->
      if Option.is_some (Request.header client req) then warn_once_about ip;
      handler req
    | (Some _ | None) as peer ->
      let last_first name = List.rev (Field.members (Request.headers req) name) in
      let client, place = farthest ~is_proxy ~place:0 peer (last_first client) in
      let host = Option.bind host (fun name -> at 1 (last_first name)) in
      let id = Option.bind id (fun name -> Request.header name req) in
      handler
        (Request.sent_by (Request.Private.passed_on req) ?client
           ?scheme:(Option.bind (at place (last_first scheme)) scheme_of)
           ?host:(if Option.fold host ~none:false ~some:Target.is_authority then host else None)
           ?id:(if Option.fold id ~none:false ~some:Exchange.may_be_id then id else None))

(* The same path at [site], which is an origin. *)
let send_to site req =
  let { Target.path; query; segments = _ } = Request.target req in
  let query = Option.fold query ~none:"" ~some:(fun query -> "?" ^ query) in
  (* A browser would keep a 308 for good. When a wrong setting sends it around in a
     circle, it would go on after the setting has been repaired. *)
  Response.redirect ~status:`Permanent_redirect (site ^ path ^ query)
  |> Response.set_header "cache-control" "no-cache"

let moved_to site =
  let (_ : Origin.t) = Origin.named ~by:"Kirin.moved_to" site in
  send_to site

let canonical ?(from = []) site =
  let origin_of = Origin.named ~by:"Kirin.canonical" in
  let origin = origin_of site in
  let other host =
    if Origin.names_host origin host then
      invalid_arg (Printf.sprintf "Kirin.canonical: %S would be sent to itself" host);
    origin_of ("https://" ^ host)
  in
  let others = List.map other from in
  let has_https = String.starts_with ~prefix:"https:" (String.lowercase_ascii site) in
  let is_elsewhere req host =
    let without_https = Request.scheme req = Some `Http in
    (* Some proxies write the port also where a browser leaves it out. *)
    let host = if without_https then Origin.without_usual_port "http:" host else host in
    List.exists (fun other -> Origin.names_host other host) others
    || (has_https && without_https && Origin.names_host origin host)
  in
  fun handler req ->
    if Option.fold (Request.host req) ~none:false ~some:(is_elsewhere req) then send_to site req
    else handler req
