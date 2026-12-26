(** Cookie handling module *)

(* [lifetime] and [flags] are attributes as they are sent. They are written once,
   when the cookie is declared, so that setting and deleting it cannot disagree
   about them. *)
type t = {
  name : string;
  domain : string option;
  path : string;
  lifetime : string;  (* Max-Age *)
  flags : string;     (* Secure, HttpOnly and SameSite *)
}

(* RFC 9110 section 5.6.2. *)
let is_token_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9'
  | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '.' | '^' | '_' | '`' | '|' | '~' ->
    true
  | _ -> false

(* RFC 1034 section 3.5, with the digit in front that RFC 1123 section 2.1
   allows. *)
let is_label label =
  let length = String.length label in
  length >= 1 && length <= 63
  && label.[0] <> '-'
  && label.[length - 1] <> '-'
  && String.for_all
       (function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' -> true | _ -> false)
       label

let is_host_name name =
  String.length name <= 253 && List.for_all is_label (String.split_on_char '.' name)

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
    (Option.fold domain ~none:false ~some:(fun d -> not (is_host_name d)))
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
  refuse_if
    ((has_prefix "__http-" || has_prefix "__host-http-") && not (secure && http_only))
    "an __Http- or __Host-Http- name needs Secure and HttpOnly";
  {
    name;
    domain;
    path;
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

(* The two sides of the first "=". *)
let cut text =
  Option.map
    (fun i ->
      ( String.trim (String.sub text 0 i),
        String.trim (String.sub text (i + 1) (String.length text - i - 1)) ))
    (String.index_opt text '=')

let get_all req =
  Http.Header.get_multi (Request.headers req) "cookie"
  |> List.concat_map (String.split_on_char ';')
  |> List.filter_map cut
  |> List.map (fun (name, value) -> name, decode value)

let get t req = List.assoc_opt t.name (get_all req)

let set_cookie = "set-cookie"

(* Whether [line], a Set-Cookie value, sets the cookie that [t] declares. A
   browser tells its cookies apart by name, domain and path. When a line has an
   attribute twice, the last one counts. *)
let sets t line =
  match List.map cut (String.split_on_char ';' line) with
  | Some (name, _) :: attributes when String.equal name t.name ->
    let last_first =
      List.filter_map Fun.id attributes
      |> List.rev_map (fun (key, value) -> String.lowercase_ascii key, value)
    in
    List.assoc_opt "domain" last_first = t.domain
    && List.assoc_opt "path" last_first = Some t.path
  | [] | (Some _ | None) :: _ -> false

let send t ~lifetime value resp =
  let others = List.filter (fun line -> not (sets t line)) in
  let headers = Http.Header.update_all (Response.headers resp) set_cookie others in
  let domain = Option.fold t.domain ~none:"" ~some:(fun d -> "; Domain=" ^ d) in
  Response.with_header set_cookie
    (String.concat "" [ t.name; "="; value; domain; "; Path="; t.path; lifetime; t.flags ])
    { resp with Response.headers }

let set t value resp = send t ~lifetime:t.lifetime (encode value) resp

(* Expires is for clients that do not know Max-Age. *)
let delete t resp =
  send t ~lifetime:"; Max-Age=0; Expires=Thu, 01 Jan 1970 00:00:00 GMT" "" resp

module Signed = struct
  type cookie = t

  type key = { current : string; previous : string list }

  (* The output length of SHA-256. RFC 2104 section 3 discourages a shorter
     HMAC key. *)
  let min_key_length = 32

  let key ?(previous = []) current =
    if List.exists (fun k -> String.length k < min_key_length) (current :: previous) then
      invalid_arg (Printf.sprintf "Cookie.Signed.key: a key needs %d bytes or more" min_key_length);
    { current; previous }

  type t = { cookie : cookie; key : key; valid_for : int }

  let make ?domain ?path ?max_age ?secure ?http_only ?same_site ~key ~valid_for name =
    if valid_for <= 0 then
      invalid_arg (Printf.sprintf "Cookie.Signed.make: %S: valid_for is not positive" name);
    { cookie = make ?domain ?path ?max_age ?secure ?http_only ?same_site name; key; valid_for }

  (* Each field goes in after its length, so that no two different lists of
     fields sign the same bytes. The first one names the format. *)
  let signature t ~secret ~set_at ~valid_for value =
    [ "kirin signed cookie 1"; t.cookie.name; set_at; valid_for; value ]
    |> List.concat_map (fun field -> [ string_of_int (String.length field); ":"; field ])
    |> Digestif.SHA256.hmacv_string ~key:secret
    |> Digestif.SHA256.to_raw_string
    |> Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet

  let time = function
    | Some clock -> Eio.Time.now clock
    | None -> Time_compat.now ()

  (* The time is rounded up, so that no value ends early. *)
  let set ?clock t value resp =
    let set_at = string_of_int (int_of_float (Float.ceil (time clock))) in
    let valid_for = string_of_int t.valid_for in
    let signature = signature t ~secret:t.key.current ~set_at ~valid_for value in
    set t.cookie (String.concat "." [ set_at; valid_for; signature; value ]) resp

  (* How far the clock of another server may be ahead, in seconds. Kerberos
     recommends the same (RFC 4120 section 8.2). *)
  let clock_skew = 300.

  (* The value and the time it was set. *)
  let read t ~now text =
    match String.split_on_char '.' text with
    | set_at :: valid_for :: given :: (_ :: _ as rest) -> (
      let value = String.concat "." rest in
      let signed_with secret =
        Eqaf.equal given (signature t ~secret ~set_at ~valid_for value)
      in
      match int_of_string_opt set_at, int_of_string_opt valid_for with
      | Some set_at, Some valid_for
        when List.exists signed_with (t.key.current :: t.key.previous) ->
        let age = now -. float_of_int set_at in
        (* The declaration may have changed since. The shorter time counts. *)
        if age >= -.clock_skew && age < float_of_int (min valid_for t.valid_for) then
          Ok (set_at, value)
        else Error `Expired
      | (Some _ | None), (Some _ | None) -> Error `Invalid)
    | [] | [ _ ] | [ _; _ ] | [ _; _; _ ] -> Error `Invalid

  let get ?clock t req =
    let now = time clock in
    let answers =
      List.filter_map
        (fun (name, text) ->
          if String.equal name t.cookie.name then Some (read t ~now text) else None)
        (get_all req)
    in
    (* When both were set in the same second, the later one in the request is
       taken: of two cookies with equally long paths, browsers send the older
       one first. *)
    let later a b = if fst a > fst b then a else b in
    match List.filter_map Result.to_option answers with
    | first :: others -> Ok (snd (List.fold_left later first others))
    | [] ->
      Error
        (if answers = [] then `Missing
         else if List.mem (Error `Expired) answers then `Expired
         else `Invalid)

  let delete t resp = delete t.cookie resp
end
