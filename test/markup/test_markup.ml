(* Reads HTML as a browser does, after the standard:
   https://html.spec.whatwg.org/multipage/parsing.html#tokenization

   What the standard calls a parse error is a failure here, because a program that writes
   HTML has no reason for one. So is what Kirin never writes: comments, values without
   quotes, [<br/>], and names of characters other than the five below. The rules for what
   is inside of [svg] and [math] are not here. *)

type token =
  | Doctype of string
  | Start of string * (string * string) list
  | End of string
  | Text of string

let pp ppf = function
  | Doctype text -> Format.fprintf ppf "<!doctype %s>" text
  | Start (name, attributes) ->
    Format.fprintf ppf "<%s" name;
    List.iter (fun (name, value) -> Format.fprintf ppf " %s=%S" name value) attributes;
    Format.fprintf ppf ">"
  | End name -> Format.fprintf ppf "</%s>" name
  | Text text -> Format.fprintf ppf "%S" text

exception Parse_error of string

let fail text offset what =
  let rest = String.sub text offset (min 40 (String.length text - offset)) in
  raise (Parse_error (Printf.sprintf "byte %d: %s: %S" offset what rest))

let is_space = function '\t' | '\n' | '\012' | ' ' -> true | _ -> false
let is_letter = function 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false
let is_digit = function '0' .. '9' -> true | _ -> false
let ends_name c = is_space c || c = '/' || c = '>'

(* The first position from [i] on where [found] holds, or the end of [text]. *)
let rec find found text i =
  if i < String.length text && not (found text.[i]) then find found text (i + 1) else i

(* Is [part], which is in small letters, at [i]? *)
let has_at text i part =
  i + String.length part <= String.length text
  && String.equal part (String.lowercase_ascii (String.sub text i (String.length part)))

(* The same for the beginning of a tag, such as ["</title"], with the whole name. *)
let has_tag_at text i tag =
  let after = i + String.length tag in
  has_at text i tag && after < String.length text && ends_name text.[after]

(* https://html.spec.whatwg.org/multipage/parsing.html#preprocessing-the-input-stream *)
let with_plain_line_breaks text =
  let out = Buffer.create (String.length text) in
  String.iteri
    (fun i c ->
      match c with
      | '\r' -> Buffer.add_char out '\n'
      | '\n' when i > 0 && text.[i - 1] = '\r' -> ()
      | c -> Buffer.add_char out c)
    text;
  Buffer.contents out

(* {1 Character references} *)

let named = [ ("amp", "&"); ("lt", "<"); ("gt", ">"); ("quot", "\""); ("apos", "'") ]

let numbered digits =
  match int_of_string_opt digits with
  | Some code when code > 0 && Uchar.is_valid code ->
    let out = Buffer.create 4 in
    Buffer.add_utf_8_uchar out (Uchar.of_int code);
    Some (Buffer.contents out)
  | Some _ | None -> None

(* What the ampersand at [i] stands for, and the position after it. *)
let reference text i =
  let stop = find (fun c -> not (is_letter c || is_digit c || c = '#')) text (i + 1) in
  let name = String.sub text (i + 1) (stop - i - 1) in
  if name = "" then ("&", i + 1)
  else
    let from first = String.sub name first (String.length name - first) in
    let character =
      if has_at name 0 "#x" then numbered ("0x" ^ from 2)
      else if has_at name 0 "#" then numbered (from 1)
      else List.assoc_opt name named
    in
    match character with
    | Some character when stop < String.length text && text.[stop] = ';' -> (character, stop + 1)
    | Some _ | None -> fail text i "no reference to a character"

let as_it_is text start stop =
  let part = String.sub text start (stop - start) in
  if String.contains part '\000' then fail text start "a NUL" else part

let with_references text start stop =
  let out = Buffer.create (stop - start) in
  let rec from i =
    if i < stop then
      match text.[i] with
      | '&' ->
        let character, next = reference text i in
        Buffer.add_string out character;
        from next
      | '\000' -> fail text i "a NUL"
      | c ->
        Buffer.add_char out c;
        from (i + 1)
  in
  from start;
  Buffer.contents out

(* {1 Tags} *)

(* The name that begins at [start], and where it ends. *)
let tag_name text start =
  let stop = find ends_name text start in
  if stop = start || not (is_letter text.[start]) then fail text start "no name of a tag";
  (String.lowercase_ascii (as_it_is text start stop), stop)

(* What follows the name of an attribute, and the position after it. *)
let attribute_value text i =
  if i >= String.length text || text.[i] <> '=' then ("", i)
  else
    match if i + 1 < String.length text then text.[i + 1] else ' ' with
    | ('"' | '\'') as quote ->
      let stop = find (Char.equal quote) text (i + 2) in
      if stop + 1 >= String.length text || not (ends_name text.[stop + 1]) then
        fail text i "a value that does not end";
      (with_references text (i + 2) stop, stop + 1)
    | _ -> fail text i "a value without quotes"

(* The attributes from [i] on, and the position after the tag. *)
let rec attributes text i found =
  let i = find (fun c -> not (is_space c)) text i in
  if i >= String.length text then fail text i "a tag that does not end"
  else
    match text.[i] with
    | '>' -> (List.rev found, i + 1)
    | '"' | '\'' | '<' | '=' | '/' -> fail text i "no name of an attribute"
    | _ ->
      let stop = find (fun c -> ends_name c || c = '=') text i in
      let name = String.lowercase_ascii (as_it_is text i stop) in
      if String.exists (function '"' | '\'' | '<' -> true | _ -> false) name then
        fail text i "a name of an attribute with a quote or a bracket";
      if List.mem_assoc name found then fail text i "a second attribute with this name";
      let value, next = attribute_value text stop in
      attributes text next ((name, value) :: found)

(* {1 What is inside of an element} *)

type content =
  | Html
  | Text_with_references
  | Text_as_it_is
  | Script

let content ~scripting = function
  | "title" | "textarea" -> Text_with_references
  | "style" | "iframe" | "noembed" | "noframes" | "xmp" -> Text_as_it_is
  | "noscript" when scripting -> Text_as_it_is
  | "script" -> Script
  | _ -> Html

let rec text_end name text i =
  if i >= String.length text then fail text i ("no end tag for " ^ name)
  else if has_tag_at text i ("</" ^ name) then i
  else text_end name text (i + 1)

(* After [<!--], a [<script] in a script needs an end tag of its own, up to the next [-->]. *)
type script_state = Plain | Escaped | Escaped_twice

let script_end text i =
  let rec from i state =
    if i >= String.length text then fail text i "no end tag for script"
    else
      match state with
      | (Plain | Escaped) when has_tag_at text i "</script" -> i
      | Plain when has_at text i "<!--" -> from (i + 2) Escaped
      | (Escaped | Escaped_twice) when has_at text i "-->" -> from (i + 3) Plain
      | Escaped when has_tag_at text i "<script" -> from (i + 7) Escaped_twice
      | Escaped_twice when has_tag_at text i "</script" -> from (i + 8) Escaped
      | Plain | Escaped | Escaped_twice -> from (i + 1) state
  in
  from i Plain

(* {1 The whole text} *)

(* [scripting] is whether the browser runs scripts: then it does not read what is inside of
   [noscript]. *)
let read ?(scripting = false) html =
  let text = with_plain_line_breaks html in
  let rec next i tokens =
    if i >= String.length text then List.rev tokens
    else if text.[i] <> '<' then begin
      let stop = find (Char.equal '<') text i in
      next stop (Text (with_references text i stop) :: tokens)
    end
    else if has_at text i "<!doctype " then begin
      let stop = find (Char.equal '>') text i in
      next (stop + 1) (Doctype (as_it_is text (i + 10) stop) :: tokens)
    end
    else if has_at text i "</" then begin
      let name, stop = tag_name text (i + 2) in
      if stop = String.length text || text.[stop] <> '>' then
        fail text i "an end tag with more than a name";
      next (stop + 1) (End name :: tokens)
    end
    else begin
      let name, stop = tag_name text (i + 1) in
      let attributes, start = attributes text stop [] in
      let start =
        match name with
        | ("pre" | "textarea" | "listing") when start < String.length text && text.[start] = '\n' ->
          start + 1
        | _ -> start
      in
      let tokens = Start (name, attributes) :: tokens in
      let text_up_to stop read =
        next stop (if stop = start then tokens else Text (read text start stop) :: tokens)
      in
      match content ~scripting name with
      | Html -> next start tokens
      | Text_with_references -> text_up_to (text_end name text start) with_references
      | Text_as_it_is -> text_up_to (text_end name text start) as_it_is
      | Script -> text_up_to (script_end text start) as_it_is
    end
  in
  next 0 []

(* {1 Questions about what was read} *)

(* The attributes of every element with this name. *)
let elements name tokens =
  List.filter_map
    (function
      | Start (found, attributes) when String.equal found name -> Some attributes
      | Doctype _ | Start _ | End _ | Text _ -> None)
    tokens

(* What is inside of each element [name]. None of them is inside of another. *)
let inside name tokens =
  let add (found, current) token =
    match (current, token) with
    | None, Start (start, _) when String.equal start name -> (found, Some [])
    | Some content, End stop when String.equal stop name -> (List.rev content :: found, None)
    | Some content, (Doctype _ | Start _ | End _ | Text _) -> (found, Some (token :: content))
    | None, (Doctype _ | Start _ | End _ | Text _) -> (found, None)
  in
  List.rev (fst (List.fold_left add ([], None) tokens))

(* All text, without what is around it. *)
let text tokens =
  String.concat ""
    (List.filter_map
       (function Text text -> Some text | Doctype _ | Start _ | End _ -> None)
       tokens)
