(* Makes one OCaml module of the examples in documents, for the compiler to check. Nobody
   runs them: each is the body of a functor that is never applied.

   {1 Documents}

   A line at the margin begins something new, as it does for a reader. So one example can
   show several expressions, one below the other.

   An example uses names that it does not explain, such as [routes] or [db]. They get the
   type that fits. Types and modules need more than that. A comment in front of the example
   declares them, and readers of the page do not see it:

     <!-- with
     open Kirin.Html
     type order = { id : int }
     module Weather : sig type t val find : string -> t option end
     -->

   A block with a [val] describes an interface, and has to say the same as the module that
   it is about. That is [Kirin]. In [val Static.load : ...] it is [Kirin.Static], and a
   comment can name one too:

     <!-- interface of Kirin.Schema -->

   A document about changes shows how something was written before. The lines from a comment
   that begins with [Before] to one that begins with [After] are left out:

     (* Before *)
     Kirin.query_opt "page" req

     (* After *)
     Kirin.query "page" req

   And there is <!-- not checked: WHY -->.

   {1 Interfaces}

   The code between the brackets of odoc, in a comment of an .mli file. It can use the modules
   of its library as they are, such as [Response] in lib/. A value of the interface needs its
   module, as in [Response.text], or an [open]. What an example takes for granted is in an
   ordinary comment at the margin, which nobody sees in the documentation. That is for all
   examples after it:

     (* with
        open Kirin.Html
        type seat = { id : string; name : string } *)

   What is no OCaml says what it is, as in {@json[ ... ]}. *)

(* Some lines of a file, and the number of the first one. *)
type piece = { line : int; text : string }

(* Where an example stands. *)
type context = {
  opened : string list;
  values : string list;  (* of the interface around it *)
  declared : piece list;
}

type block =
  | Example of context * piece
  | Interface of { of_ : string; code : piece }

(* What the comment in front of a block says about it. *)
type note = With of piece | Interface_of of string | Not_checked

(* What follows [prefix] in [text]. *)
let after prefix text =
  if String.starts_with ~prefix text then
    let start = String.length prefix in
    Some (String.sub text start (String.length text - start))
  else None

(* The lexer has to know the keywords before it reads. *)
let lexbuf_of text =
  Lexer.init ();
  Lexing.from_string text

(* {1 What stands in an example} *)

(* The lines keep their numbers. *)
let without_the_past code =
  let look is_past line =
    let is_past =
      String.starts_with ~prefix:"(* Before" line
      || (is_past && not (String.starts_with ~prefix:"(* After" line))
    in
    (is_past, if is_past then "" else line)
  in
  String.split_on_char '\n' code |> List.fold_left_map look false |> snd |> String.concat "\n"

(* What cannot begin anything, so it belongs to the lines above it. *)
let goes_on : Parser.token -> bool = function
  | AMPERAMPER | AND | BAR | BARBAR | COLON | COLONCOLON | COLONEQUAL | COMMA | DO | DONE | ELSE | END
  | EQUAL | GREATER | IN | INFIXOP0 _ | INFIXOP1 _ | INFIXOP2 _ | INFIXOP3 _ | INFIXOP4 _ | LESSMINUS
  | MINUSGREATER | RBRACE | RBRACKET | RPAREN | SEMI | SEMISEMI | STAR | THEN | WITH | EOF -> true
  | _ -> false

(* What has to be followed by something. *)
let needs_more : Parser.token -> bool = function
  | AMPERAMPER | AND | BAR | BARBAR | BEGIN | COLON | COLONCOLON | COLONEQUAL | COMMA | DO | ELSE | EQUAL
  | FUN | FUNCTION | IF | IN | INFIXOP0 _ | INFIXOP1 _ | INFIXOP2 _ | INFIXOP3 _ | INFIXOP4 _ | LBRACE
  | LBRACKET | LESSMINUS | LPAREN | MATCH | MINUSGREATER | OF | SEMI | SEMISEMI | SIG | STAR | STRUCT
  | THEN | TRY | WHEN | WITH -> true
  | _ -> false

(* [code] with [;;] between what begins at the margin. The lines keep their numbers. *)
let one_below_the_other code =
  let lexbuf = lexbuf_of code and out = Buffer.create (String.length code) in
  let copy start stop = Buffer.add_substring out code start (stop - start) in
  let rec from copied (last : Parser.token) =
    match Lexer.token lexbuf with
    | EOF -> copy copied (String.length code)
    | token ->
      let start = Lexing.lexeme_start_p lexbuf in
      let is_at_the_margin = start.pos_cnum = start.pos_bol in
      if is_at_the_margin && not (goes_on token || needs_more last) then begin
        copy copied start.pos_cnum;
        Buffer.add_string out ";;";
        from start.pos_cnum token
      end
      else from copied token
  in
  match from 0 SEMISEMI with
  | () -> Buffer.contents out
  (* The compiler says what is wrong, and where. *)
  | exception Lexer.Error _ -> code

module Names = Set.Make (String)

(* An operator is none, and neither is [mod]. *)
let is_word name =
  match Lexer.token (lexbuf_of name) with
  | LIDENT _ -> true
  | _ -> false
  | exception Lexer.Error _ -> false

(* All names of values without a module in front. Some of them are defined in the example
   itself, or come from a module that it opens. Those hide the ones that we add. *)
let names_in structure =
  let names = ref Names.empty in
  let expr iterator (expression : Parsetree.expression) =
    (match expression.pexp_desc with
     | Pexp_ident { txt = Lident name; _ } when is_word name -> names := Names.add name !names
     | _ -> ());
    Ast_iterator.default_iterator.expr iterator expression
  in
  let iterator = { Ast_iterator.default_iterator with expr } in
  iterator.structure iterator structure;
  Names.elements !names

(* Nothing, when it cannot be parsed. The compiler says that too. *)
let parsed parser text = Option.value (try Some (parser (Lexing.from_string text)) with _ -> None) ~default:[]

(* A signature opens a module only for itself. The example needs it open too. *)
let opened_by { text; _ } =
  List.filter_map
    (fun (item : Parsetree.signature_item) ->
      match item.psig_desc with
      | Psig_open _ ->
        let start = item.psig_loc.loc_start.pos_cnum and stop = item.psig_loc.loc_end.pos_cnum in
        Some (String.sub text start (stop - start))
      | _ -> None)
    (parsed Parse.interface text)

(* {1 What describes an interface} *)

let describes_an_interface code =
  let lexbuf = lexbuf_of code in
  let rec has_value () =
    match Lexer.token lexbuf with
    | VAL -> true
    | LET | EOF -> false
    | _ -> has_value ()
  in
  try has_value () with Lexer.Error _ -> false

(* The module in front of the names, as in [val Static.load : ...], and the interface with
   blanks in its place. *)
let without_paths ~where code =
  let blanked = Bytes.of_string code and lexbuf = lexbuf_of code in
  let rec path start names =
    match Lexer.token lexbuf with
    | UIDENT name ->
      ignore (Lexer.token lexbuf : Parser.token);
      path start (name :: names)
    | _ ->
      Bytes.fill blanked start (Lexing.lexeme_start lexbuf - start) ' ';
      String.concat "." (List.rev names)
  in
  let rec paths found =
    match Lexer.token lexbuf with
    | EOF -> List.sort_uniq String.compare found
    | VAL -> paths (path (Lexing.lexeme_end lexbuf) [] :: found)
    | _ -> paths found
  in
  match paths [] with
  | [] | [ "" ] -> (None, code)
  | [ path ] -> (Some path, Bytes.to_string blanked)
  | _ :: _ :: _ -> failwith (where ^ ": this is about several modules. Make a block for each.")

(* {1 The blocks of a document} *)

let fence = "```"
let comment_begins = "<!--"
let comment_ends = "-->"

(* [line] is that of its first word. *)
let note_of ~where ~line comment =
  match after "with" comment with
  | Some text -> Some (With { line; text })
  | None -> (
    match after "interface of" comment with
    | Some name -> Some (Interface_of (String.trim name))
    | None -> (
      match after "not checked:" comment with
      | None -> None
      | Some why when String.trim why = "" -> failwith (where ^ ": why is it not checked?")
      | Some _ -> Some Not_checked))

let nothing = { opened = []; values = []; declared = [] }

let block_of note code =
  match note with
  | Some Not_checked -> None
  | Some (Interface_of name) -> Some (Interface { of_ = name; code })
  | Some (With declared) -> Some (Example ({ nothing with declared = [ declared ] }, code))
  | None when describes_an_interface code.text -> Some (Interface { of_ = "Kirin"; code })
  | None -> Some (Example (nothing, code))

(* The lines before the one that [ends] them, and those after it. *)
let rec until ends taken = function
  | [] -> None
  | (_, line) :: others when ends line -> Some (List.rev taken, line, others)
  | (_, line) :: others -> until ends (line :: taken) others

let text_of lines = String.concat "\n" lines

let numbered_lines text =
  List.mapi (fun index line -> (index + 1, line)) (String.split_on_char '\n' text)

(* The first section, up to the next heading of its level: in a document with a section for each
   version, what is true now. *)
let first_section lines =
  let goes_on (_, line) = not (String.starts_with ~prefix:"## " line) in
  List.to_seq lines |> Seq.drop_while goes_on |> Seq.drop 1 |> Seq.take_while goes_on |> List.of_seq

let blocks_of_document file lines =
  let where number = Printf.sprintf "%s:%d" file number in
  (* A comment is for the block right after it, with nothing but empty lines between them. *)
  let rec read note found = function
    | [] -> List.rev found
    | (line, text) :: others when String.starts_with ~prefix:comment_begins text -> (
      let ends line = String.ends_with ~suffix:comment_ends line in
      match until ends [] ((line, text) :: others) with
      | None -> failwith (where line ^ ": this comment does not end")
      | Some (before, last, others) ->
        let all = text_of (before @ [ last ]) in
        let start = String.length comment_begins in
        let length = String.length all - start - String.length comment_ends in
        let inside = String.trim (String.sub all start length) in
        read (note_of ~where:(where line) ~line inside) found others)
    | (line, text) :: others when String.starts_with ~prefix:fence text -> (
      match until (String.equal fence) [] others with
      | None -> failwith (where line ^ ": this block does not end")
      | Some (code, _, others) ->
        let is_ocaml = after fence text = Some "ocaml" in
        let block = if is_ocaml then block_of note { line = line + 1; text = text_of code } else None in
        read None (Option.to_list block @ found) others)
    | (_, line) :: others -> read (if String.trim line = "" then note else None) found others
  in
  read None [] lines

(* {1 The examples of an interface} *)

(* An example is indented like the comment around it. *)
let at_the_margin code =
  let rec indent ?(from = 0) line =
    if from = String.length line then None
    else if line.[from] = ' ' then indent ~from:(from + 1) line
    else Some from
  in
  let lines = String.split_on_char '\n' code in
  let margin = List.fold_left min max_int (List.filter_map indent lines) in
  let cut line = if indent line = None then "" else String.sub line margin (String.length line - margin) in
  text_of (List.map cut lines)

let values_of interface =
  List.filter_map
    (fun (item : Parsetree.signature_item) ->
      match item.psig_desc with
      | Psig_value { pval_name; _ } -> Some pval_name.txt
      | _ -> None)
    (parsed Parse.interface interface)

let code_begins = "{["
let begins = Str.regexp "{\\[\\|^(\\* with\\b"

let blocks_of_interface file text =
  let opened =
    match String.split_on_char '/' file with
    | "lib" :: folder :: _ :: _ -> [ "Kirin"; "Kirin_" ^ folder ]
    | _ -> [ "Kirin" ]
  in
  (* From [start] to the next [ending]. *)
  let piece start ending =
    let line = 1 + String.fold_left (fun n c -> if c = '\n' then n + 1 else n) 0 (String.sub text 0 start) in
    match Str.search_forward (Str.regexp_string ending) text start with
    | stop -> { line; text = String.sub text start (stop - start) }
    | exception Not_found -> failwith (Printf.sprintf "%s:%d: this does not end" file line)
  in
  let rec read from context found =
    match Str.search_forward begins text from with
    | exception Not_found -> List.rev found
    | _ ->
      let start = Str.match_end () in
      if Str.matched_string text = code_begins then
        let { line; text = code } = piece start "]}" in
        let block = Example (context, { line; text = at_the_margin code }) in
        read (start + String.length code) context (block :: found)
      else
        let it = piece start "*)" in
        read (start + String.length it.text) { context with declared = context.declared @ [ it ] } found
  in
  read 0 { opened; values = values_of text; declared = [] } []

(* {1 What the compiler gets} *)

let anything = "module type Anything = sig val any : 'a end\n"

(* The modules have no names, so a value in them may have a type that is not known in full. *)

(* The compiler names the place in the document. *)
let at file { line; text } = Printf.sprintf "\n# %d %S\n%s\n" line file text

(* What a name stands for that nobody has explained: a value of OCaml, or anything. *)
let unexplained name = Printf.sprintf "let %s = let %s = Hole.any in Stdlib.(%s)" name name name

let example file { opened; values; declared } { line; text } =
  let text = one_below_the_other (without_the_past text) in
  let opened = List.map (( ^ ) "open! ") opened in
  let names = names_in (parsed Parse.implementation text) in
  String.concat " "
    ([ "module _ (Hole : Anything) (Given : sig" ]
     @ opened
     @ List.map (at file) declared
     @ [ "end) = struct" ]
     @ opened
     @ List.map unexplained (List.filter (fun name -> not (List.mem name values)) names)
     (* A comment can open a module that it has declared, and declare what a module that it
        opens has too. *)
     @ [ "open! Given" ]
     @ List.concat_map opened_by declared
     @ [ "open! Given" ]
     (* The example may begin with an expression. *)
     @ [ ";;"; at file { line; text }; ";; end\n" ])

let interface file ~of_ { line; text } =
  let path, text = without_paths ~where:(Printf.sprintf "%s:%d" file line) text in
  let name = Option.value path ~default:of_ in
  Printf.sprintf "module _ = struct open! Kirin module _ : sig open! %s %s end = %s end\n" name
    (at file { line; text }) name

let checked file = function
  | Example (context, code) -> example file context code
  | Interface { of_; code } -> interface file ~of_ code

(* For whoever reads an error, [../../docs/API.md] is [docs/API.md]. *)
let rec name_of path = match after "../" path with Some path -> name_of path | None -> path

let write ~part path =
  let name = name_of path and text = In_channel.with_open_bin path In_channel.input_all in
  let blocks =
    if Filename.check_suffix name ".mli" then blocks_of_interface name text
    else blocks_of_document name (part (numbered_lines text))
  in
  List.iter (fun block -> print_string (checked name block)) blocks

let () =
  print_string anything;
  match List.tl (Array.to_list Sys.argv) with
  | [] ->
    prerr_endline "usage: examples_of [--first-section] FILE...";
    exit 2
  | "--first-section" :: paths -> List.iter (write ~part:first_section) paths
  | paths -> List.iter (write ~part:Fun.id) paths
