type t = Strong of string | Weak of string

(* The etagc of RFC 9110, 8.8.3. *)
let is_tag_char c = c = '!' || (c >= '#' && c <> '\x7f')

let checked text =
  if not (String.for_all is_tag_char text) then
    invalid_arg (Printf.sprintf "Etag: %S has a character that no tag may have" text);
  text

let strong text = Strong (checked text)

(* 128 bits. The whole hash would be twice as long, in every response and every
   request for it. *)
let digits_of_hash = 32

let beginning_of hash = String.sub (Digestif.SHA256.to_hex hash) 0 digits_of_hash
let of_sha256 hash = Strong (beginning_of hash)
let generate content = of_sha256 (Digestif.SHA256.digest_string content)

let weak parts =
  let open Digestif.SHA256 in
  (* With its length, a part cannot be taken for the end of the one before it. *)
  let feed hash part =
    feed_string (feed_string hash (string_of_int (String.length part) ^ ":")) part
  in
  Weak (beginning_of (get (List.fold_left feed empty parts)))

let text (Strong text | Weak text) = text

let map f = function
  | Strong text -> Strong (checked (f text))
  | Weak text -> Weak (checked (f text))

let weak_prefix = "W/"

let to_string = function
  | Strong text -> "\"" ^ text ^ "\""
  | Weak text -> weak_prefix ^ "\"" ^ text ^ "\""

let set tag (response : Response.t) =
  { response with headers = Http.Header.replace response.headers "etag" (to_string tag) }

(* The tag that starts at [i], and the position behind it. *)
let tag_at value i =
  let length = String.length value in
  let is_weak =
    i + 1 < length && value.[i] = weak_prefix.[0] && value.[i + 1] = weak_prefix.[1]
  in
  let start = if is_weak then i + String.length weak_prefix else i in
  if start = length || value.[start] <> '"' then None
  else
    let rec closing j =
      if j = length then None
      else if value.[j] = '"' then Some j
      else if is_tag_char value.[j] then closing (j + 1)
      else None
    in
    Option.map
      (fun stop ->
        let text = String.sub value (start + 1) (stop - start - 1) in
        (if is_weak then Weak text else Strong text), stop + 1)
      (closing (start + 1))

let parse value =
  let value = String.trim value in
  match tag_at value 0 with
  | Some (tag, stop) when stop = String.length value -> Some tag
  | Some _ | None -> None

let parse_list value =
  let length = String.length value in
  let is_separator = function ',' | ' ' | '\t' -> true | _ -> false in
  let rec from i found =
    if i = length then List.rev found
    else if is_separator value.[i] then from (i + 1) found
    else
      match tag_at value i with
      | Some (tag, stop) when stop = length || is_separator value.[stop] ->
        from stop (tag :: found)
      | Some _ | None ->
        from (Option.value (String.index_from_opt value i ',') ~default:length) found
  in
  from 0 []

let equal_strong a b =
  match a, b with
  | Strong a, Strong b -> String.equal a b
  | Weak _, (Strong _ | Weak _) | Strong _, Weak _ -> false

let equal_weak a b = String.equal (text a) (text b)
