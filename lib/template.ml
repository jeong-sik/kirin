type context = Yojson.Safe.t

let empty_context = `Assoc []
let context pairs = `Assoc (List.map (fun (name, value) -> (name, `String value)) pairs)
let context_of pairs = `Assoc pairs

(* {1 Parsed templates} *)

(* What a name in a tag refers to. The list holds the parts after the first
   dot. *)
type name =
  | Item of string list  (* this, this.a.b *)
  | Field of string * string list  (* a, a.b.c *)
  | Index
  | First
  | Last

type node =
  | Text of string
  | Value of { name : name; escape : bool }
  | Branch of { condition : name; yes : node list; no : node list }
  | Loop of { list : name; row : node list; empty : node list }
  | Include of string

type t = node list

type reason =
  | Unterminated_tag
  | Unterminated_comment
  | Tag_in_comment
  | Invisible_character of Uchar.t
  | Unknown_tag of string
  | Section_without_end of string
  | End_without_section of string
  | Wrong_end of { expected : string; found : string }
  | Else_without_section
  | Second_else of string

type error = { line : int; column : int; reason : reason }

let reason_to_string = function
  | Unterminated_tag -> "this tag has no closing braces"
  | Unterminated_comment -> "this comment has no closing --}}"
  | Tag_in_comment ->
    "another tag starts before the end of this comment; only {{!-- and --}} can enclose tags"
  | Invisible_character c ->
    Printf.sprintf "this tag has the invisible character U+%04X" (Uchar.to_int c)
  | Unknown_tag tag -> Printf.sprintf "{{%s}} is not a template tag" tag
  | Section_without_end section -> Printf.sprintf "{{#%s}} has no {{/%s}}" section section
  | End_without_section section -> Printf.sprintf "{{/%s}} ends no open section" section
  | Wrong_end { expected; found } ->
    Printf.sprintf "{{/%s}} stands where the open section needs its {{/%s}}" found expected
  | Else_without_section -> "{{else}} is outside of a section"
  | Second_else section -> Printf.sprintf "{{#%s}} has a second {{else}}" section

let error_to_string { line; column; reason } =
  Printf.sprintf "line %d, column %d: %s" line column (reason_to_string reason)

(* {1 Reading one tag} *)

let is_blank = function ' ' | '\t' | '\n' | '\r' | '\012' -> true | _ -> false

let words text =
  String.map (fun c -> if is_blank c then ' ' else c) text
  |> String.split_on_char ' '
  |> List.filter (fun word -> word <> "")

(* The characters that Handlebars allows in an identifier. *)
let is_name_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' | '$' | ':' | '?' | '\x80' .. '\xff' -> true
  | _ -> false

let name_of_string text =
  let is_field part = part <> "" && String.for_all is_name_char part in
  match String.split_on_char '.' text with
  | [ "@index" ] -> Some Index
  | [ "@first" ] -> Some First
  | [ "@last" ] -> Some Last
  | "this" :: below when List.for_all is_field below -> Some (Item below)
  | first :: below when List.for_all is_field (first :: below) -> Some (Field (first, below))
  | _ -> None

type kind = If | Unless | Each

let kind_of_string = function
  | "if" -> Some If
  | "unless" -> Some Unless
  | "each" -> Some Each
  | _ -> None

(* [label] is the tag as an error message shows it: "if user". *)
type section = { kind : kind; name : name; label : string }
type section_end = { kind : kind; name : name option; label : string }

type tag =
  | Comment
  | Leaf of node
  | Open of section
  | Else
  | End of section_end

(* The tag with this text between "{{" and "}}", if there is one. *)
let tag_of_text text =
  let label = String.concat " " in
  let sigil, words =
    match String.trim text with
    | "" -> (None, [])
    | text -> (
      match text.[0] with
      | ('#' | '/' | '>') as sigil ->
        (Some sigil, words (String.sub text 1 (String.length text - 1)))
      | _ -> (None, words text))
  in
  match (sigil, words) with
  | Some '#', [ kind; name ] -> (
    match (kind_of_string kind, name_of_string name) with
    | Some kind, Some name -> Some (Open { kind; name; label = label words })
    | None, _ | _, None -> None)
  | Some '/', [ kind ] ->
    Option.map (fun kind -> End { kind; name = None; label = label words }) (kind_of_string kind)
  | Some '/', [ kind; name ] -> (
    match (kind_of_string kind, name_of_string name) with
    | Some kind, Some name -> Some (End { kind; name = Some name; label = label words })
    | None, _ | _, None -> None)
  | Some '>', [ partial ] -> Some (Leaf (Include partial))
  | None, [ "else" ] -> Some Else
  | None, [ name ] ->
    Option.map (fun name -> Leaf (Value { name; escape = true })) (name_of_string name)
  | _ -> None

let stands_at part text i =
  i + String.length part <= String.length text && String.sub text i (String.length part) = part

(* The first place at or after [from] where [part] stands. *)
let rec find part text from =
  match String.index_from_opt text from part.[0] with
  | Some i when stands_at part text i -> Some i
  | Some i -> find part text (i + 1)
  | None -> None

(* The white space of Unicode outside of ASCII, and the spaces without a width. The
   joiners U+200C and U+200D are not here: Persian and Hindi words need them. *)
let is_invisible c =
  match Uchar.to_int c with
  | 0x85 | 0xa0 | 0x1680 | 0x2028 | 0x2029 | 0x202f | 0x205f | 0x2060 | 0x3000 | 0xfeff -> true
  | code -> 0x2000 <= code && code <= 0x200b

let find_invisible text =
  let rec find i =
    if i >= String.length text then None
    else
      let decoded = String.get_utf_8_uchar text i in
      let c = Uchar.utf_decode_uchar decoded in
      if is_invisible c then Some c else find (i + Uchar.utf_decode_length decoded)
  in
  find 0

let ( let* ) = Result.bind

(* The inside of a tag from [from] up to [closing], and the position after it. The first
   brace has to be [closing], so the search never runs into another tag. *)
let read_inside text from ~closing =
  let rec first_brace i =
    if i < String.length text && text.[i] <> '{' && text.[i] <> '}' then first_brace (i + 1) else i
  in
  let until = first_brace from in
  if not (stands_at closing text until) then Error Unterminated_tag
  else
    let inside = String.sub text from (until - from) in
    match find_invisible inside with
    | Some c -> Error (Invisible_character c)
    | None -> Ok (inside, until + String.length closing)

(* The position after the comment that has its "!" before [from]. *)
let skip_comment text from =
  let is_long = stands_at "--" text from in
  let closing = if is_long then "--}}" else "}}" in
  match (find closing text from, find "{{" text from) with
  | None, _ -> Error (if is_long then Unterminated_comment else Unterminated_tag)
  | Some close, Some tag when tag < close && not is_long -> Error Tag_in_comment
  | Some close, (Some _ | None) -> Ok (close + String.length closing)

(* The tag whose "{{" is at [at], and the position after it. *)
let read_tag text at =
  let rec first_visible i =
    if i < String.length text && is_blank text.[i] then first_visible (i + 1) else i
  in
  let from = at + 2 in
  let first = first_visible from in
  if stands_at "{" text from then
    let* raw, next = read_inside text (from + 1) ~closing:"}}}" in
    match name_of_string (String.trim raw) with
    | Some name -> Ok (Leaf (Value { name; escape = false }), next)
    | None -> Error (Unknown_tag (Printf.sprintf "{%s}" (String.trim raw)))
  else if stands_at "!" text first then
    let* next = skip_comment text (first + 1) in
    Ok (Comment, next)
  else
    let* tag, next = read_inside text from ~closing:"}}" in
    match tag_of_text tag with
    | Some known -> Ok (known, next)
    | None -> Error (Unknown_tag (String.trim tag))

(* {1 Parsing} *)

(* What ended a run of nodes; [next] is the position after it. *)
type stop =
  | End_of_text
  | At_else of { at : int; next : int }
  | At_end of { at : int; next : int; tag : section_end }

let node_of_section ({ kind; name; label = _ } : section) ~body ~otherwise =
  match kind with
  | If -> Branch { condition = name; yes = body; no = otherwise }
  | Unless -> Branch { condition = name; yes = otherwise; no = body }
  | Each -> Loop { list = name; row = body; empty = otherwise }

(* Errors carry the position of the tag that they are about. *)
let rec parse_nodes text nodes from =
  let with_text until =
    if until > from then Text (String.sub text from (until - from)) :: nodes else nodes
  in
  match find "{{" text from with
  | None -> Ok (List.rev (with_text (String.length text)), End_of_text)
  | Some at -> (
    let nodes = with_text at in
    let* tag, next = Result.map_error (fun reason -> (at, reason)) (read_tag text at) in
    match tag with
    | Comment -> parse_nodes text nodes next
    | Leaf node -> parse_nodes text (node :: nodes) next
    | Open section ->
      let* node, next = parse_section text ~opened_at:at section next in
      parse_nodes text (node :: nodes) next
    | Else -> Ok (List.rev nodes, At_else { at; next })
    | End tag -> Ok (List.rev nodes, At_end { at; next; tag }))

and parse_section text ~opened_at section from =
  let* body, stop = parse_nodes text [] from in
  let* otherwise, stop =
    match stop with
    | At_else { at = _; next } -> parse_nodes text [] next
    | At_end _ | End_of_text -> Ok ([], stop)
  in
  match stop with
  | At_end { at; next; tag } ->
    let same_name = match tag.name with None -> true | Some name -> name = section.name in
    if tag.kind = section.kind && same_name then
      Ok (node_of_section section ~body ~otherwise, next)
    else Error (at, Wrong_end { expected = section.label; found = tag.label })
  | At_else { at; next = _ } -> Error (at, Second_else section.label)
  | End_of_text -> Error (opened_at, Section_without_end section.label)

(* Line and column from 1. A column is a character, not a byte. *)
let error_at text (at, reason) =
  let line = ref 1 and column = ref 1 in
  for i = 0 to at - 1 do
    match text.[i] with
    | '\n' ->
      incr line;
      column := 1
    | '\x80' .. '\xbf' -> ()  (* the rest of a UTF-8 character *)
    | _ -> incr column
  done;
  { line = !line; column = !column; reason }

let parse text =
  let text = Byte_order_mark.strip text in
  let parsed =
    let* nodes, stop = parse_nodes text [] 0 in
    match stop with
    | End_of_text -> Ok nodes
    | At_else { at; next = _ } -> Error (at, Else_without_section)
    | At_end { at; next = _; tag } -> Error (at, End_without_section tag.label)
  in
  Result.map_error (error_at text) parsed

let parse_exn text =
  match parse text with
  | Ok t -> t
  | Error error -> invalid_arg ("Template.parse_exn: " ^ error_to_string error)

(* {1 Looking names up} *)

type scope =
  | Whole of context
  | Row of { item : context; index : int; is_last : bool; outer : scope }

let field name = function `Assoc pairs -> List.assoc_opt name pairs | _ -> None

let rec below path value =
  match path with
  | [] -> Some value
  | name :: path -> Option.bind (field name value) (below path)

(* The innermost scope that has the field decides, also when it holds null. *)
let rec find_field name = function
  | Whole context -> field name context
  | Row { item; outer; index = _; is_last = _ } -> (
    match field name item with
    | Some value -> Some value
    | None -> find_field name outer)

let resolve scope name : context option =
  match (name, scope) with
  | Item path, (Whole item | Row { item; _ }) -> below path item
  | Field (first, path), _ -> Option.bind (find_field first scope) (below path)
  | Index, Row { index; _ } -> Some (`Int index)
  | First, Row { index; _ } -> Some (`Bool (index = 0))
  | Last, Row { is_last; _ } -> Some (`Bool is_last)
  | (Index | First | Last), Whole _ -> None

let text_of_value : context -> string = function
  | `String text -> text
  | `Int i -> string_of_int i
  | `Intlit digits -> digits
  | `Float f -> (
    match Decimal.of_float f with
    | Some decimal -> Decimal.to_string decimal
    | None -> string_of_float f)
  | `Bool b -> string_of_bool b
  | `Null -> ""
  | `Assoc _ -> "[object]"
  | _ -> "[array]"  (* `List, and `Tuple and `Variant of yojson 2 *)

let is_true : context option -> bool = function
  | None | Some (`Null | `Bool false | `String "" | `Int 0 | `List []) -> false
  | Some (`Float f) -> f <> 0.0
  | Some _ -> true

(* {1 Rendering} *)

type partials = string -> t option

let no_partials _ = None

let add_escaped out text =
  String.iter
    (function
      | '&' -> Buffer.add_string out "&amp;"
      | '<' -> Buffer.add_string out "&lt;"
      | '>' -> Buffer.add_string out "&gt;"
      | '"' -> Buffer.add_string out "&quot;"
      | '\'' -> Buffer.add_string out "&#x27;"
      | c -> Buffer.add_char out c)
    text

let html_escape text =
  let out = Buffer.create (String.length text) in
  add_escaped out text;
  Buffer.contents out

(* Partials are looked up while rendering, because a partial that includes
   itself for the children of an item is a normal way to print a tree. A cycle
   that never ends has to be stopped here. 32 levels are far more than a page
   with layout, sidebar and snippet needs. *)
let max_partial_depth = 32

(* The depth alone does not bound the work: a partial that includes itself
   twice expands 2^32 - 1 times within 32 levels. *)
let max_partial_expansions = 100_000

(* The state of one render. The flags keep a runaway include to one warning
   per limit. *)
type rendering = {
  out : Buffer.t;
  partials : partials;
  mutable expansions_left : int;
  mutable depth_reported : bool;
  mutable budget_reported : bool;
}

let rec add_nodes r ~depth scope nodes = List.iter (add_node r ~depth scope) nodes

and add_node r ~depth scope = function
  | Text text -> Buffer.add_string r.out text
  | Value { name; escape } -> (
    match resolve scope name with
    | None -> ()
    | Some value ->
      let text = text_of_value value in
      if escape then add_escaped r.out text else Buffer.add_string r.out text)
  | Branch { condition; yes; no } ->
    add_nodes r ~depth scope (if is_true (resolve scope condition) then yes else no)
  | Loop { list; row; empty } -> (
    match resolve scope list with
    | Some (`List (_ :: _ as items)) -> add_rows r ~depth ~outer:scope ~row 0 items
    | Some _ | None -> add_nodes r ~depth scope empty)
  | Include partial -> add_partial r ~depth scope partial

and add_rows r ~depth ~outer ~row index = function
  | [] -> ()
  | item :: rest ->
    let is_last = match rest with [] -> true | _ :: _ -> false in
    add_nodes r ~depth (Row { item; index; is_last; outer }) row;
    add_rows r ~depth ~outer ~row (index + 1) rest

and add_partial r ~depth scope partial =
  if depth >= max_partial_depth then begin
    if not r.depth_reported then begin
      r.depth_reported <- true;
      Logger.warn
        "[template] partial %S nested deeper than %d (cyclic include?); rendering it as empty"
        partial max_partial_depth
    end
  end
  else if r.expansions_left <= 0 then begin
    if not r.budget_reported then begin
      r.budget_reported <- true;
      Logger.warn
        "[template] more than %d partial expansions in one render (cyclic include?); \
         rendering %S and later partials as empty"
        max_partial_expansions partial
    end
  end
  else
    match r.partials partial with
    | None -> ()
    | Some nodes ->
      r.expansions_left <- r.expansions_left - 1;
      add_nodes r ~depth:(depth + 1) scope nodes

let render ?(partials = no_partials) context t =
  let r =
    { out = Buffer.create 1024;
      partials;
      expansions_left = max_partial_expansions;
      depth_reported = false;
      budget_reported = false }
  in
  add_nodes r ~depth:0 (Whole context) t;
  Buffer.contents r.out

let html ?partials context t = Response.html (render ?partials context t)

let interpolate = Phrase.interpolate
