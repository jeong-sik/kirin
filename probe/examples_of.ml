(* examples_of FILE.md [--into DIRECTORY]

   Makes OCaml modules of the examples in a document. The compiler checks them, and nobody
   runs them: each is the body of a functor that is never applied.

   An example uses names that it does not explain, such as [routes] or [db]. They get the
   type that fits. Types and modules need more than that. They are in a comment in front of
   the example, which readers of the page do not see:

     <!-- with
     type order = { id : int }
     -->

   A block with a [val] describes an interface, and has to say the same as the module that
   it is about. That is [Kirin], or the one that a comment names:

     <!-- interface of Kirin.Schema -->

   And there is <!-- not checked: WHY -->. *)

type note =
  | With of string
  | Interface_of of string
  | Not_checked

type block = { line : int; note : note option; code : string }

let fence = "```"
let starts prefix text = String.starts_with ~prefix text

let after prefix text =
  String.trim (String.sub text (String.length prefix) (String.length text - String.length prefix))

(* What a comment says, without its marks. *)
let note_of ~where text =
  let text = String.trim text in
  if starts "with" text then Some (With (after "with" text))
  else if starts "interface of" text then Some (Interface_of (after "interface of" text))
  else if starts "not checked:" text then
    if after "not checked:" text = "" then failwith (where ^ ": why is it not checked?")
    else Some Not_checked
  else None

let comment_begins = "<!--"
let comment_ends = "-->"

(* The lines up to the one that [ends], and those behind it. *)
let rec until ends taken = function
  | [] -> None
  | (_, line) :: others when ends line -> Some (List.rev taken, others)
  | (_, line) :: others -> until ends (line :: taken) others

let blocks_of file lines =
  let where number = Printf.sprintf "%s:%d" file number in
  let rec read note found = function
    | [] -> List.rev found
    | (number, line) :: others when starts comment_begins line -> (
      let ends line = String.ends_with ~suffix:comment_ends (String.trim line) in
      let without_marks text =
        let text = after comment_begins text in
        String.sub text 0 (String.length text - String.length comment_ends)
      in
      if ends line then read (note_of ~where:(where number) (without_marks (String.trim line))) found others
      else
        match until ends [] others with
        | None -> failwith (where number ^ ": this comment does not end")
        | Some (inside, others) ->
          let first = after comment_begins line in
          read (note_of ~where:(where number) (String.concat "\n" (first :: inside))) found others)
    | (number, line) :: others when starts fence line -> (
      match until (fun line -> String.equal (String.trim line) fence) [] others with
      | None -> failwith (where number ^ ": this block does not end")
      | Some (code, others) ->
        let found =
          if String.equal (after fence line) "ocaml" then
            { line = number + 1; note; code = String.concat "\n" code } :: found
          else found
        in
        read None found others)
    | (_, line) :: others -> read (if String.trim line = "" then note else None) found others
  in
  read None [] lines

let parse parser code = parser (Lexing.from_string code)

let is_interface code =
  match parse Parse.interface code with
  | exception _ -> false
  | items ->
    let has_value (item : Parsetree.signature_item) =
      match item.psig_desc with
      | Psig_value _ | Psig_module { pmd_type = { pmty_desc = Pmty_signature _; _ }; _ } -> true
      | _ -> false
    in
    List.exists has_value items

module Names = Set.Make (String)

(* All names of values without a module in front. Some of them are defined in the example
   itself, or come from a module that it opens: those hide the ones that we add. *)
let names_in code =
  let names = ref Names.empty in
  let is_word name = match name.[0] with 'a' .. 'z' | '_' -> true | _ -> false in
  let expr iterator (expression : Parsetree.expression) =
    (match expression.pexp_desc with
     | Pexp_ident { txt = Lident name; _ } when is_word name -> names := Names.add name !names
     | _ -> ());
    Ast_iterator.default_iterator.expr iterator expression
  in
  let iterator = { Ast_iterator.default_iterator with expr } in
  iterator.structure iterator (parse Parse.implementation code);
  !names

let anything = "module type Anything = sig val any : 'a end\n"

let checked file { line; note; code } =
  let source = Printf.sprintf "# %d %S\n%s\n" line file code in
  let interface_of name =
    Printf.sprintf "module type Line_%d = sig open! Kirin open! %s\n%send\nmodule _ : Line_%d = %s\n" line
      name source line name
  in
  let example hidden =
    let names =
      match names_in (hidden ^ "\n;;\n" ^ code) with
      | names -> Names.elements names
      (* The compiler says what is wrong, and where. *)
      | exception _ -> []
    in
    let holes = List.map (Printf.sprintf "let %s = Hole.any") names |> String.concat " " in
    (* An example may begin with an expression. *)
    Printf.sprintf "module Line_%d (Hole : Anything) = struct %s open! Stdlib\n%s\n;;\n%send\n" line holes
      hidden source
  in
  match note with
  | Some Not_checked -> None
  | Some (Interface_of name) -> Some (interface_of name)
  | Some (With hidden) -> Some (example hidden)
  | None -> Some (if is_interface code then interface_of "Kirin" else example "")

let read_lines file =
  In_channel.with_open_text file In_channel.input_all
  |> String.split_on_char '\n'
  |> List.mapi (fun index line -> (index + 1, line))

let () =
  let blocks file = blocks_of file (read_lines file) in
  match Sys.argv with
  | [| _; file; "--as"; name |] ->
    print_string anything;
    List.iter (fun block -> Option.iter print_string (checked name block)) (blocks_of name (read_lines file))
  (* For somebody who wants to see all mistakes at once. *)
  | [| _; file; "--into"; directory |] ->
    List.iter
      (fun block ->
        Option.iter
          (fun code ->
            let path = Filename.concat directory (Printf.sprintf "line_%05d.ml" block.line) in
            Out_channel.with_open_text path (fun channel -> output_string channel (anything ^ code)))
          (checked file block))
      (blocks file)
  | _ -> prerr_endline "usage: examples_of FILE.md (--as NAME | --into DIRECTORY)"; exit 2
