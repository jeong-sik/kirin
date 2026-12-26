(** What a browser does with cookies, as far as the tests need it: the storage
    and retrieval rules of RFC 6265bis sections 5.7 and 5.8, with the newer name
    prefixes of draft-ietf-httpbis-layered-cookies. It reads the header lines
    itself and shares no code with [Kirin.Cookie]. *)

type stored = {
  name : string;
  value : string;
  domain : string;
  host_only : bool;
  path : string;
  secure : bool;
  persistent : bool;  (* It has a [Max-Age]. *)
}

(* The cookies are in the order in which they were created. *)
type t = { https : bool; stored : stored list }

let empty ~https = { https; stored = [] }

(** The host that the app runs on, unless a test names another. *)
let app = "app.example.com"

(* "key=value", or "key" alone. *)
let cut s =
  match String.index_opt s '=' with
  | None -> String.trim s, ""
  | Some i ->
    ( String.trim (String.sub s 0 i),
      String.trim (String.sub s (i + 1) (String.length s - i - 1)) )

let domain_matches ~domain host = host = domain || String.ends_with ~suffix:("." ^ domain) host

(** The jar after the browser has read [line], a Set-Cookie value that [host]
    sent. *)
let receive_line ?(host = app) jar line =
  match List.map cut (String.split_on_char ';' line) with
  | [] -> jar
  | (name, value) :: attributes ->
    (* Of an attribute that comes twice, the last one counts. *)
    let attributes = List.rev_map (fun (k, v) -> String.lowercase_ascii k, v) attributes in
    let attribute key = List.assoc_opt key attributes in
    let cookie =
      {
        name;
        value;
        domain = Option.value (attribute "domain") ~default:host;
        host_only = attribute "domain" = None;
        path = Option.value (attribute "path") ~default:"/";
        secure = List.mem_assoc "secure" attributes;
        persistent = List.mem_assoc "max-age" attributes;
      }
    in
    let has_prefix prefix = String.starts_with ~prefix (String.lowercase_ascii name) in
    let refused =
      not (domain_matches ~domain:cookie.domain host)
      || (cookie.secure && not jar.https)
      || (attribute "samesite" = Some "None" && not cookie.secure)
      || (has_prefix "__secure-" && not cookie.secure)
      || has_prefix "__host-"
         && not (cookie.secure && cookie.host_only && attribute "path" = Some "/")
      || (has_prefix "__http-" || has_prefix "__host-http-")
         && not (cookie.secure && List.mem_assoc "httponly" attributes)
      || String.length name + String.length value > 4096
    in
    let expired =
      match attribute "max-age" with
      | Some seconds -> int_of_string seconds <= 0
      | None -> false
    in
    let same c =
      c.name = name && c.domain = cookie.domain && c.host_only = cookie.host_only
      && c.path = cookie.path
    in
    if refused then jar
    else
      let stored =
        if expired then List.filter (fun c -> not (same c)) jar.stored
        else if List.exists same jar.stored then
          (* The new one takes over the time of creation. *)
          List.map (fun c -> if same c then cookie else c) jar.stored
        else jar.stored @ [ cookie ]
      in
      { jar with stored }

(** The jar after the browser has read [resp]. *)
let receive ?host jar resp =
  Http.Header.get_multi (Kirin.Response.headers resp) "set-cookie"
  |> List.fold_left (receive_line ?host) jar

(** The jar after the browser was closed and opened again. *)
let close jar = { jar with stored = List.filter (fun cookie -> cookie.persistent) jar.stored }

let path_matches ~cookie_path path =
  path = cookie_path
  || String.starts_with ~prefix:cookie_path path
     && (String.ends_with ~suffix:"/" cookie_path || path.[String.length cookie_path] = '/')

(** The headers that a request for [path] on [host] carries because of the jar.
    Cookies with a longer path come first, then those that were created
    earlier. *)
let headers ?(host = app) jar path =
  let is_sent c =
    (if c.host_only then host = c.domain else domain_matches ~domain:c.domain host)
    && path_matches ~cookie_path:c.path path
    && (jar.https || not c.secure)
  in
  match
    List.filter is_sent jar.stored
    |> List.stable_sort (fun a b -> compare (String.length b.path) (String.length a.path))
    |> List.map (fun c -> c.name ^ "=" ^ c.value)
  with
  | [] -> []
  | pairs -> [ "cookie", String.concat "; " pairs ]
