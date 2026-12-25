type t = { path : string; segments : string list; query : string option }

type error =
  | Unknown_form
  | Bad_character of char
  | Bad_escape
  | Dot_segment

let pp_error ppf = function
  | Unknown_form -> Format.pp_print_string ppf "the target is neither a path nor an http URL"
  | Bad_character c -> Format.fprintf ppf "the target contains %C" c
  | Bad_escape -> Format.pp_print_string ppf "the path is not percent-encoded UTF-8"
  | Dot_segment -> Format.pp_print_string ppf "the path has a \".\" or \"..\" segment"

let ( let* ) = Result.bind

let hex_value = function
  | '0' .. '9' as c -> Some (Char.code c - Char.code '0')
  | 'a' .. 'f' as c -> Some (Char.code c - Char.code 'a' + 10)
  | 'A' .. 'F' as c -> Some (Char.code c - Char.code 'A' + 10)
  | _ -> None

let percent_decode s =
  let len = String.length s in
  let out = Buffer.create len in
  let rec go i =
    if i = len then Ok (Buffer.contents out)
    else
      match s.[i] with
      | '%' when i + 2 < len -> (
          match hex_value s.[i + 1], hex_value s.[i + 2] with
          | Some high, Some low ->
            Buffer.add_char out (Char.chr ((high * 16) + low));
            go (i + 3)
          | None, _ | _, None -> Error Bad_escape)
      | '%' -> Error Bad_escape
      | c ->
        Buffer.add_char out c;
        go (i + 1)
  in
  if String.contains s '%' then go 0 else Ok s

let segment s =
  let* decoded = percent_decode s in
  if decoded = "." || decoded = ".." then Error Dot_segment
  else if String.contains decoded '\000' || not (String.is_valid_utf_8 decoded) then
    Error Bad_escape
  else Ok decoded

(* The segments of a path that starts with a slash. *)
let segments path =
  if path = "/" then Ok []
  else
    let rec decode = function
      | [] -> Ok []
      | s :: rest ->
        let* s = segment s in
        let* rest = decode rest in
        Ok (s :: rest)
    in
    match String.split_on_char '/' path with
    | "" :: parts -> decode parts
    | _ -> Error Unknown_form

let find_char p s =
  let rec go i = if i = String.length s then None else if p s.[i] then Some s.[i] else go (i + 1) in
  go 0

(* Browsers leave characters such as '|', '"' and '[' as they are, although
   RFC 3986 does not allow them, and everyone reads them the same way. *)
let forbidden_in_query c = c <= ' ' || c = '\x7f' || c = '#'

(* Some programs read a backslash as a slash. *)
let forbidden_in_path c = forbidden_in_query c || c = '\\'

let refuse forbidden s =
  match find_char forbidden s with
  | Some c -> Error (Bad_character c)
  | None -> Ok ()

(* RFC 9112 §3.2.1: an absolute path and an optional query. *)
let origin_form s =
  let path, query =
    match String.index_opt s '?' with
    | None -> s, None
    | Some i -> String.sub s 0 i, Some (String.sub s (i + 1) (String.length s - i - 1))
  in
  let* () = refuse forbidden_in_path path in
  let* () = Option.fold ~none:(Ok ()) ~some:(refuse forbidden_in_query) query in
  let* segments = segments path in
  Ok { path; segments; query }

(* RFC 3986 §3.2.2. *)
let is_registered_name_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '.' | '_' | '~' | '%'
  | '!' | '$' | '&' | '\'' | '(' | ')' | '*' | '+' | ',' | ';' | '=' -> true
  | _ -> false

let is_ip_literal_char = function
  | 'a' .. 'f' | 'A' .. 'F' | '0' .. '9' | ':' | '.' -> true
  | _ -> false

let is_port s = String.for_all (function '0' .. '9' -> true | _ -> false) s

let is_authority s =
  let after i = String.sub s i (String.length s - i) in
  let is_port_part s = s = "" || (s.[0] = ':' && is_port (String.sub s 1 (String.length s - 1))) in
  match s with
  | "" -> false
  | _ when s.[0] = '[' -> (
      match String.index_opt s ']' with
      | None | Some 1 -> false
      | Some close ->
        String.for_all is_ip_literal_char (String.sub s 1 (close - 1))
        && is_port_part (after (close + 1)))
  | _ ->
    let host_end = Option.value (String.index_opt s ':') ~default:(String.length s) in
    host_end > 0
    && String.for_all is_registered_name_char (String.sub s 0 host_end)
    && is_port_part (after host_end)

let after_scheme s =
  let after prefix =
    let len = String.length prefix in
    if String.length s >= len && String.lowercase_ascii (String.sub s 0 len) = prefix then
      Some (String.sub s len (String.length s - len))
    else None
  in
  match after "http://" with
  | Some _ as rest -> rest
  | None -> after "https://"

(* RFC 9112 §3.2.2: a whole URL, as a client sends it to a proxy. *)
let absolute_form s =
  match after_scheme s with
  | None -> Error Unknown_form
  | Some rest ->
    let is_end_of_authority = function '/' | '?' -> true | _ -> false in
    let authority_end =
      let rec go i = if i = String.length rest || is_end_of_authority rest.[i] then i else go (i + 1) in
      go 0
    in
    let authority = String.sub rest 0 authority_end in
    let resource = String.sub rest authority_end (String.length rest - authority_end) in
    if not (is_authority authority) then Error Unknown_form
    else
      (* "http://host" and "http://host?q" name the path "/". *)
      let resource = if String.starts_with ~prefix:"/" resource then resource else "/" ^ resource in
      let* target = origin_form resource in
      Ok (Some authority, target)

let parse s =
  if String.starts_with ~prefix:"/" s then
    let* target = origin_form s in
    Ok (None, target)
  else absolute_form s
