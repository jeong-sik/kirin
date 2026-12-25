(** Cookie handling module *)

(* The attributes as they are sent. They are written once, when the cookie is
   declared, so that setting and deleting it cannot disagree about them. *)
type t = {
  name : string;
  scope : string;     (* Domain and Path *)
  lifetime : string;  (* Max-Age *)
  flags : string;     (* Secure, HttpOnly and SameSite *)
}

(* RFC 9110 section 5.6.2. *)
let is_token_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9'
  | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '.' | '^' | '_' | '`' | '|' | '~' ->
    true
  | _ -> false

(* RFC 1123 has no underscore, but hosts that use one exist and browsers
   accept their cookies. *)
let is_host_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '.' | '_' -> true
  | _ -> false

(* The av-octet of RFC 6265bis section 4.1.1. *)
let is_path_char = function
  | ';' -> false
  | ' ' .. '~' -> true
  | _ -> false

let make ?domain ?(path = "/") ?max_age ?(secure = true) ?(http_only = true) ?(same_site = `Lax)
    name =
  let refuse_if condition reason =
    if condition then invalid_arg (Printf.sprintf "Cookie.make: %S: %s" name reason)
  in
  let all accepted s = s <> "" && String.for_all accepted s in
  (* Browsers compare these prefixes without regard to case. *)
  let has_prefix prefix = String.starts_with ~prefix (String.lowercase_ascii name) in
  refuse_if (not (all is_token_char name)) "the name is not a token";
  refuse_if
    (Option.fold domain ~none:false ~some:(fun d -> not (all is_host_char d)))
    "the domain is not a host name";
  refuse_if (not (String.starts_with ~prefix:"/" path)) "the path does not start with /";
  refuse_if (not (all is_path_char path)) "the path has a ;, a control character or a non-ASCII one";
  refuse_if
    (Option.fold max_age ~none:false ~some:(fun seconds -> seconds <= 0))
    "max_age is not positive";
  refuse_if (same_site = `None && not secure) "SameSite=None needs Secure";
  refuse_if (has_prefix "__secure-" && not secure) "a __Secure- name needs Secure";
  refuse_if
    (has_prefix "__host-" && not (secure && path = "/" && Option.is_none domain))
    "a __Host- name needs Secure, the path / and no domain";
  {
    name;
    scope = Option.fold domain ~none:"" ~some:(fun d -> "; Domain=" ^ d) ^ "; Path=" ^ path;
    lifetime = Option.fold max_age ~none:"" ~some:(Printf.sprintf "; Max-Age=%d");
    flags =
      String.concat ""
        [
          (if secure then "; Secure" else "");
          (if http_only then "; HttpOnly" else "");
          (match same_site with
           | `Strict -> "; SameSite=Strict"
           | `Lax -> "; SameSite=Lax"
           | `None -> "; SameSite=None");
        ];
  }

(* The cookie-octet of RFC 6265 section 4.1.1, without the percent sign that
   starts an escape. *)
let is_plain_octet = function
  | '!' | '#' .. '$' | '&' .. '+' | '-' .. ':' | '<' .. '[' | ']' .. '~' -> true
  | _ -> false

let encode value =
  let buf = Buffer.create (String.length value) in
  String.iter
    (fun c ->
      if is_plain_octet c then Buffer.add_char buf c
      else Printf.bprintf buf "%%%02X" (Char.code c))
    value;
  Buffer.contents buf

let hex_digit = function
  | '0' .. '9' as c -> Some (Char.code c - Char.code '0')
  | 'a' .. 'f' as c -> Some (Char.code c - Char.code 'a' + 10)
  | 'A' .. 'F' as c -> Some (Char.code c - Char.code 'A' + 10)
  | _ -> None

(* The byte that an escape at [i] stands for. *)
let escaped_at text i =
  if text.[i] = '%' && i + 2 < String.length text then
    match hex_digit text.[i + 1], hex_digit text.[i + 2] with
    | Some high, Some low -> Some (Char.chr ((high * 16) + low))
    | None, _ | _, None -> None
  else None

let decode text =
  let buf = Buffer.create (String.length text) in
  let rec from i =
    if i < String.length text then
      match escaped_at text i with
      | Some byte -> Buffer.add_char buf byte; from (i + 3)
      | None -> Buffer.add_char buf text.[i]; from (i + 1)
  in
  from 0;
  Buffer.contents buf

let parse_pair pair =
  match String.index_opt pair '=' with
  | None -> None
  | Some i ->
    let after = String.sub pair (i + 1) (String.length pair - i - 1) in
    Some (String.trim (String.sub pair 0 i), decode (String.trim after))

let get_all req =
  Http.Header.get_multi (Request.headers req) "cookie"
  |> List.concat_map (String.split_on_char ';')
  |> List.filter_map parse_pair

let get t req = List.assoc_opt t.name (get_all req)

let set_cookie = "set-cookie"

(* Whether [line], a Set-Cookie value, sets the cookie that [t] declares. A
   browser tells stored cookies apart by name, domain and path. A value has no
   semicolon, so the attributes start at the first one. *)
let sets t line =
  String.starts_with ~prefix:(t.name ^ "=") line
  && match String.index_opt line ';' with
     | None -> false
     | Some i ->
       let attributes = String.sub line i (String.length line - i) in
       String.starts_with ~prefix:(t.scope ^ ";") (attributes ^ ";")

let send t ~lifetime value resp =
  let others = List.filter (fun line -> not (sets t line)) in
  let headers = Http.Header.update_all (Response.headers resp) set_cookie others in
  Response.with_header set_cookie
    (String.concat "" [ t.name; "="; value; t.scope; lifetime; t.flags ])
    { resp with Response.headers }

let set t value resp = send t ~lifetime:t.lifetime (encode value) resp

(* Expires is for clients that do not know Max-Age. *)
let delete t resp =
  send t ~lifetime:"; Max-Age=0; Expires=Thu, 01 Jan 1970 00:00:00 GMT" "" resp

(* ============================================================
   Signed Cookies (HMAC-based)
   ============================================================ *)

(** Secret key for signing (should be set by application) *)
let secret_key = ref ""

(** Set the secret key for cookie signing *)
let set_secret key =
  if String.length key < 32 then
    failwith "Cookie secret key must be at least 32 characters"
  else
    secret_key := key

(** Sign a value using HMAC-SHA256 *)
let sign value =
  if !secret_key = "" then
    failwith "Cookie secret key not set. Call Kirin.Cookie.set_secret first."
  else
    let hmac = Digestif.SHA256.hmac_string ~key:!secret_key value in
    Base64.encode_exn (Digestif.SHA256.to_raw_string hmac)

(** Verify and extract signed value *)
let verify signed_value =
  try
    match String.rindex_opt signed_value '.' with
    | Some idx ->
      let value = String.sub signed_value 0 idx in
      let signature = String.sub signed_value (idx + 1) (String.length signed_value - idx - 1) in
      let expected_sig = sign value in
      if Eqaf.equal signature expected_sig then
        Some value
      else
        None
    | None -> None
  with Failure _ | Invalid_argument _ -> None

(** Get a signed cookie value *)
let get_signed t req =
  match get t req with
  | Some signed_value -> verify signed_value
  | None -> None

(** Set a signed cookie *)
let set_signed t value resp = set t (value ^ "." ^ sign value) resp
