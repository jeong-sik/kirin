(* RFC 3986 section 2.3 *)
let is_unreserved = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '.' | '_' | '~' -> true
  | _ -> false

(* What stays as it is in a part. The two signs mean nothing in a path, and are common in
   names, as in [/@name]. *)
let is_plain = function ':' | '@' -> true | c -> is_unreserved c

let encode text = Octets.escape ~plain:is_plain (Octets.to_utf_8 text)

(* Stands for what no address can have. *)
let unwritable = "\u{FFFD}"

(* {!Kirin_http.Target.parse} refuses what this replaces, because browsers and proxies
   do something else with it than to send it.
   https://url.spec.whatwg.org/#double-dot-path-segment *)
let writable = function
  | "." | ".." -> unwritable
  | part -> String.concat unwritable (String.split_on_char '\000' part)

let path ?(query = []) ?fragment parts =
  let parts =
    match parts with
    | "" :: others -> unwritable :: others
    | parts -> parts
  in
  let path = "/" ^ String.concat "/" (List.map (fun part -> encode (writable part)) parts) in
  let query = match query with [] -> "" | fields -> "?" ^ Urlencoded.encode fields in
  let fragment = match fragment with None -> "" | Some id -> "#" ^ encode id in
  path ^ query ^ fragment

(* RFC 3986 section 2: reserved, unreserved, and the sign of what is encoded already. *)
let is_for_addresses = function
  | ':' | '/' | '?' | '#' | '[' | ']' | '@' -> true
  | '!' | '$' | '&' | '\'' | '(' | ')' | '*' | '+' | ',' | ';' | '=' -> true
  | '%' -> true
  | c -> is_unreserved c

let ascii address = Octets.escape ~plain:is_for_addresses address

let script_scheme = "javascript:"

(* https://url.spec.whatwg.org/#concept-basic-url-parser: control characters and spaces in
   front of an address do not count, and tabs and line breaks do not count anywhere. *)
let is_script address =
  let length = String.length address in
  let rec reads_scheme i matched =
    matched = String.length script_scheme
    || i < length
       &&
       match address.[i] with
       | '\t' | '\n' | '\r' -> reads_scheme (i + 1) matched
       | c -> Char.lowercase_ascii c = script_scheme.[matched] && reads_scheme (i + 1) (matched + 1)
  in
  let rec first i = if i < length && address.[i] <= ' ' then first (i + 1) else i in
  reads_scheme (first 0) 0

let block_script address = if is_script address then "about:blank#blocked" else address
