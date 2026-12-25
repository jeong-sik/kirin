(** What a browser does with cookies, as far as the tests need it: the storage
    rules of RFC 6265bis section 5.7 with the newer name prefixes of
    draft-ietf-httpbis-layered-cookies, and the Cookie header. It reads the
    header lines itself and shares no code with [Kirin.Cookie]. *)

type stored = {
  name : string;
  value : string;
  domain : string option;
  path : string;
  secure : bool;
}

type t = { https : bool; stored : stored list }

let empty ~https = { https; stored = [] }

(* "key=value", or "key" alone. *)
let cut s =
  match String.index_opt s '=' with
  | None -> String.trim s, ""
  | Some i ->
    ( String.trim (String.sub s 0 i),
      String.trim (String.sub s (i + 1) (String.length s - i - 1)) )

let receive_line jar line =
  match List.map cut (String.split_on_char ';' line) with
  | [] -> jar
  | (name, value) :: attributes ->
    let attributes = List.map (fun (k, v) -> String.lowercase_ascii k, v) attributes in
    let attribute key = List.assoc_opt key attributes in
    let cookie =
      {
        name;
        value;
        domain = attribute "domain";
        path = Option.value (attribute "path") ~default:"/";
        secure = List.mem_assoc "secure" attributes;
      }
    in
    let has_prefix prefix = String.starts_with ~prefix (String.lowercase_ascii name) in
    let refused =
      (cookie.secure && not jar.https)
      || (attribute "samesite" = Some "None" && not cookie.secure)
      || (has_prefix "__secure-" && not cookie.secure)
      || has_prefix "__host-"
         && not (cookie.secure && cookie.domain = None && attribute "path" = Some "/")
      || (has_prefix "__http-" || has_prefix "__host-http-")
         && not (cookie.secure && List.mem_assoc "httponly" attributes)
      || String.length name + String.length value > 4096
    in
    let expired =
      match attribute "max-age" with
      | Some seconds -> int_of_string seconds <= 0
      | None -> false
    in
    let same c = c.name = name && c.domain = cookie.domain && c.path = cookie.path in
    if refused then jar
    else
      let others = List.filter (fun c -> not (same c)) jar.stored in
      { jar with stored = (if expired then others else others @ [ cookie ]) }

(** The jar after the browser has read [resp]. *)
let receive jar resp =
  Http.Header.get_multi (Kirin.Response.headers resp) "set-cookie"
  |> List.fold_left receive_line jar

let path_matches ~cookie_path path =
  path = cookie_path
  || String.starts_with ~prefix:cookie_path path
     && (String.ends_with ~suffix:"/" cookie_path || path.[String.length cookie_path] = '/')

(** The headers that a request for [path] carries because of the jar. *)
let headers jar path =
  let pairs =
    List.filter
      (fun c -> path_matches ~cookie_path:c.path path && (jar.https || not c.secure))
      jar.stored
    |> List.stable_sort (fun a b -> compare (String.length b.path) (String.length a.path))
    |> List.map (fun c -> c.name ^ "=" ^ c.value)
  in
  if pairs = [] then [] else [ "cookie", String.concat "; " pairs ]
