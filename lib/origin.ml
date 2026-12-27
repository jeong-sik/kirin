type t =
  | Null
  | Origin of { scheme : string; authority : string }

let null = Null

(* The port that a browser leaves out. *)
let usual_port = function
  | "https:" -> Some ":443"
  | "http:" -> Some ":80"
  | _ -> None

let without_usual_port scheme authority =
  match usual_port scheme with
  | Some suffix when String.ends_with ~suffix authority ->
    String.sub authority 0 (String.length authority - String.length suffix)
  | Some _ | None -> authority

(* The host of a URL can have more letters (RFC 3986, section 3.2.2), but no server has them in
   its name. Whoever writes a star means a wildcard, and whoever writes a comma two names. *)
let is_host text =
  let is_in_a_name = function
    | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | ':' | '[' | ']' -> true
    | _ -> false
  in
  Kirin_http.Target.is_authority text && String.for_all is_in_a_name text

let parse text =
  match String.split_on_char '/' (String.lowercase_ascii text) with
  | [ "null" ] -> Some Null
  | [ scheme; ""; authority ]
    when String.ends_with ~suffix:":" scheme && is_host authority ->
    Some (Origin { scheme; authority = without_usual_port scheme authority })
  | _ -> None

let named ~by text =
  match parse text with
  | Some (Origin _ as origin) -> origin
  | Some Null | None ->
    invalid_arg (Printf.sprintf "%s: %S does not look like https://example.com" by text)

let equal a b =
  match a, b with
  | Null, Null -> true
  | Origin a, Origin b ->
    String.equal a.scheme b.scheme && String.equal a.authority b.authority
  | Null, Origin _ | Origin _, Null -> false

let host_name authority =
  match String.rindex_opt authority ':' with
  | Some colon when not (String.ends_with ~suffix:"]" authority) ->
    String.sub authority 0 colon
  | Some _ | None -> authority

let loopback_names = [ "localhost"; "127.0.0.1"; "[::1]" ]

let is_loopback = function
  | Null -> false
  | Origin { authority; scheme = _ } -> List.mem (host_name authority) loopback_names

let names_host origin host =
  match origin with
  | Origin { scheme; authority } ->
    String.equal authority (without_usual_port scheme (String.lowercase_ascii host))
  | Null -> false
