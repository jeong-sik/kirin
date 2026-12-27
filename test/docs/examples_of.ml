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

   The code between the brackets of odoc, in a comment of an .mli file. It can use the names
   of its library as they are: [Response.text] in lib/, and [connect] in lib/db/kirin_db.mli.
   Nobody can hide a declaration there, so an example has to declare its own types. What is
   no OCaml says what it is, as in {@json[ ... ]}. *)

type note =
  | With of { line : int; declarations : string }
  | Interface_of of string
  | Not_checked

type block = { line : int; note : note option; code : string }

(* {1 The document} *)

let fence = "```"
let comment_begins = "<!--"
let comment_ends = "-->"

(* What follows [prefix] in [text]. *)
let after prefix text =
  if String.starts_with ~prefix text then
    let start = String.length prefix in
    Some (String.sub text start (String.length text - start))
  else None

(* What a comment says about the example that follows. [line] is that of its first word. *)
let note_of ~where ~line text =
  match after "with" text with
  | Some declarations -> Some (With { line; declarations })
  | None -> (
    match after "interface of" text with
    | Some name -> Some (Interface_of (String.trim name))
    | None -> (
      match after "not checked:" text with
      | None -> None
      | Some why when String.trim why = "" -> failwith (where ^ ": why is it not checked?")
      | Some _ -> Some Not_checked))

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

let blocks_of file lines =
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
        read None (if is_ocaml then { line = line + 1; note; code = text_of code } :: found else found) others)
    | (_, line) :: others -> read (if String.trim line = "" then note else None) found others
  in
  read None [] lines

(* {1 The comments of an interface} *)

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

let code_begins = Str.regexp_string "{["
let code_ends = Str.regexp_string "]}"

let blocks_of_interface file text =
  let library =
    match String.split_on_char '/' file with
    | "lib" :: folder :: _ :: _ -> "Kirin_" ^ folder
    | _ -> "Kirin"
  in
  let lines_between start stop =
    String.fold_left (fun n c -> if c = '\n' then n + 1 else n) 0 (String.sub text start (stop - start))
  in
  let rec read line from found =
    match Str.search_forward code_begins text from with
    | exception Not_found -> List.rev found
    | start ->
      let line = line + lines_between from start in
      let start = Str.match_end () in
      let stop = Str.search_forward code_ends text start in
      let code = at_the_margin (String.sub text start (stop - start)) in
      let note = Some (With { line; declarations = "open Kirin open " ^ library }) in
      read (line + lines_between start stop) stop ({ line; note; code } :: found)
  in
  read 1 0 []

(* {1 An example} *)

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
  let lexbuf = Lexing.from_string code and out = Buffer.create (String.length code) in
  let copy start stop = Buffer.add_substring out code start (stop - start) in
  Lexer.init ();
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

(* All names of values without a module in front. Some of them are defined in the example
   itself, or come from a module that it opens. Those hide the ones that we add. *)
let names_in structure =
  let names = ref Names.empty in
  let is_word name = match name.[0] with 'a' .. 'z' | '_' -> true | _ -> false in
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
let opened_by declarations =
  List.filter_map
    (fun (item : Parsetree.signature_item) ->
      match item.psig_desc with
      | Psig_open _ ->
        let start = item.psig_loc.loc_start.pos_cnum and stop = item.psig_loc.loc_end.pos_cnum in
        Some (String.sub declarations start (stop - start))
      | _ -> None)
    (parsed Parse.interface declarations)

(* {1 An interface} *)

let describes_an_interface code =
  let lexbuf = Lexing.from_string code in
  Lexer.init ();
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
  let blanked = Bytes.of_string code and lexbuf = Lexing.from_string code in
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
  Lexer.init ();
  match paths [] with
  | [] | [ "" ] -> (None, code)
  | [ path ] -> (Some path, Bytes.to_string blanked)
  | _ :: _ :: _ -> failwith (where ^ ": this is about several modules. Make a block for each.")

(* {1 What the compiler gets} *)

let anything = "module type Anything = sig val any : 'a end\n"

(* The modules have no names, so a value in them may have a type that is not known in full. *)

(* The compiler names the place in the document. *)
let at file line text = Printf.sprintf "\n# %d %S\n%s\n" line file text

let example file ~line ~declared:(declared_at, declarations) code =
  let code = one_below_the_other (without_the_past code) in
  let unknown = List.map (Printf.sprintf "let %s = Hole.any") (names_in (parsed Parse.implementation code)) in
  String.concat " "
    ([ "module _ (Hole : Anything) (Given : sig"; at file declared_at declarations; "end) = struct" ]
     @ unknown
     @ [ "open! Stdlib open! Given" ]
     @ opened_by declarations
     (* The example may begin with an expression. *)
     @ [ ";;"; at file line code; ";; end\n" ])

let interface file ~line ~of_:name code =
  let path, code = without_paths ~where:(Printf.sprintf "%s:%d" file line) code in
  let name = Option.value path ~default:name in
  Printf.sprintf "module _ = struct open! Kirin module _ : sig open! %s %s end = %s end\n" name
    (at file line code) name

let checked file { line; note; code } =
  match note with
  | Some Not_checked -> None
  | Some (Interface_of name) -> Some (interface file ~line ~of_:name code)
  | Some (With { line = declared_at; declarations }) ->
    Some (example file ~line ~declared:(declared_at, declarations) code)
  | None when describes_an_interface code -> Some (interface file ~line ~of_:"Kirin" code)
  | None -> Some (example file ~line ~declared:(line, "") code)

(* For whoever reads an error, [../../docs/API.md] is [docs/API.md]. *)
let rec name_of path = match after "../" path with Some path -> name_of path | None -> path

let write ~part path =
  let name = name_of path in
  let text = In_channel.with_open_bin path In_channel.input_all in
  let blocks =
    if Filename.check_suffix name ".mli" then blocks_of_interface name text
    else blocks_of name (part (numbered_lines text))
  in
  List.iter (fun block -> Option.iter print_string (checked name block)) blocks

let () =
  print_string anything;
  match List.tl (Array.to_list Sys.argv) with
  | [] ->
    prerr_endline "usage: examples_of [--first-section] FILE...";
    exit 2
  | "--first-section" :: paths -> List.iter (write ~part:first_section) paths
  | paths -> List.iter (write ~part:Fun.id) paths
