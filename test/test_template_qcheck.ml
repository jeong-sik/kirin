(* Random templates, written in every spelling that the parser has to accept,
   against an evaluator that works on the tree they were written from. The
   evaluator knows nothing of text, so a section that the parser closes at the
   wrong place, or an [else] that it gives to the wrong section, shows as a
   difference. *)

module Template = Kirin.Template
module I18n = Kirin.I18n

type kind = If | Unless | Each

type tree =
  | Text of string
  | Value of string
  | Section of { kind : kind; name : string; body : tree list; otherwise : tree list option }

(* {1 Writing} *)

(* What the author may choose: blanks inside the braces, and the name in the
   end tag. *)
type spelling = { blank : string; name_at_end : bool }

let keyword = function If -> "if" | Unless -> "unless" | Each -> "each"

let rec write out spellings tree =
  let spelling = Queue.pop spellings in
  Queue.push spelling spellings;
  let tag text = Printf.bprintf out "{{%s%s%s}}" spelling.blank text spelling.blank in
  match tree with
  | Text text -> Buffer.add_string out text
  | Value name -> tag name
  | Section { kind; name; body; otherwise } ->
    tag (Printf.sprintf "#%s %s" (keyword kind) name);
    List.iter (write out spellings) body;
    Option.iter
      (fun otherwise ->
        tag "else";
        List.iter (write out spellings) otherwise)
      otherwise;
    tag ("/" ^ keyword kind ^ if spelling.name_at_end then " " ^ name else "")

let text_of spellings trees =
  let out = Buffer.create 256 in
  let queue = Queue.of_seq (List.to_seq spellings) in
  List.iter (write out queue) trees;
  Buffer.contents out

(* {1 Evaluating} *)

(* The scopes from the inside out. *)
let rec find name = function
  | [] -> `Null
  | (`Assoc fields : Yojson.Safe.t) :: outer -> (
    match List.assoc_opt name fields with Some value -> value | None -> find name outer)
  | _ :: outer -> find name outer

let rec evaluate scopes trees = String.concat "" (List.map (evaluate_one scopes) trees)

and evaluate_one scopes = function
  | Text text -> text
  | Value name -> (
    match find name scopes with
    | `Int i -> string_of_int i
    | `Bool b -> string_of_bool b
    | `Null -> ""
    | `List _ -> "[array]"
    | _ -> failwith "a value that no generated context has")
  | Section { kind; name; body; otherwise } -> (
    let otherwise = Option.value otherwise ~default:[] in
    let holds = match find name scopes with `Bool false | `Null | `Int 0 | `List [] -> false | _ -> true in
    match (kind, find name scopes) with
    | If, _ -> evaluate scopes (if holds then body else otherwise)
    | Unless, _ -> evaluate scopes (if holds then otherwise else body)
    | Each, `List (_ :: _ as items) ->
      String.concat "" (List.map (fun item -> evaluate (item :: scopes) body) items)
    | Each, _ -> evaluate scopes otherwise)

(* {1 Generating} *)

(* Some names start with another name; the lists are named like flags. *)
let names = [ "a"; "ab"; "a_b"; "b"; "list"; "lists" ]

let one_of values = QCheck2.Gen.(oneof (List.map return values))
let gen_name = one_of names
let for_each_name gen = QCheck2.Gen.(list_size (return (List.length names)) gen)

let gen_tree =
  let open QCheck2.Gen in
  let leaf =
    oneof [ map (fun text -> Text text) (one_of [ "x"; " "; "\n"; "{"; "}"; "}}"; "if"; "{ {" ]);
            map (fun name -> Value name) gen_name ]
  in
  (* A brace directly before a tag would make it another tag. *)
  let run gen = map (List.concat_map (fun tree -> [ tree; Text "." ])) (list_size (int_range 0 3) gen) in
  sized_size (int_range 0 4)
    (fix (fun self depth ->
       if depth = 0 then leaf
       else
         let trees = run (self (depth - 1)) in
         oneof
           [ leaf;
             map3
               (fun kind name (body, otherwise) -> Section { kind; name; body; otherwise })
               (one_of [ If; Unless; Each ])
               gen_name
               (pair trees (option trees)) ]))

let gen_trees =
  QCheck2.Gen.(map (List.concat_map (fun tree -> [ tree; Text "." ])) (list_size (int_range 1 4) gen_tree))

let gen_context =
  let open QCheck2.Gen in
  let scalar = oneof [ map (fun b -> `Bool b) bool; map (fun i -> `Int i) (int_range 0 2); return `Null ] in
  (* An object with a value for about half of the names. *)
  let object_of value =
    map
      (fun values ->
        let fields = List.combine names values in
        `Assoc (List.filter_map (fun (name, value) -> Option.map (fun v -> (name, v)) value) fields))
      (for_each_name (oneof [ return None; map Option.some value ]))
  in
  let value = oneof [ scalar; map (fun rows -> `List rows) (list_size (int_range 0 3) (object_of scalar)) ] in
  map (fun context -> (context : Yojson.Safe.t)) (object_of value)

let gen_spellings =
  let open QCheck2.Gen in
  list_size (int_range 1 7)
    (map2 (fun blank name_at_end -> { blank; name_at_end }) (one_of [ ""; " "; "\n\t" ]) bool)

let prop_parse_and_render =
  QCheck2.Test.make ~name:"rendered text is the value of the tree" ~count:5_000
    ~print:(fun (trees, context, spellings) ->
      Printf.sprintf "%S\n%s" (text_of spellings trees) (Yojson.Safe.to_string context))
    QCheck2.Gen.(triple gen_trees gen_context gen_spellings)
    (fun (trees, context, spellings) ->
      match Template.parse (text_of spellings trees) with
      | Error error -> QCheck2.Test.fail_report (Template.error_to_string error)
      | Ok template ->
        let expected = evaluate [ context ] trees and found = Template.render context template in
        if String.equal expected found then true
        else QCheck2.Test.fail_reportf "expected %S\nfound    %S" expected found)

(* {1 Any text} *)

(* Pieces of tags in any order: most of it is no template. *)
let gen_text =
  QCheck2.Gen.(
    map (String.concat "")
      (list_size (int_range 0 12)
         (one_of
            [ "{"; "}"; "{{"; "}}"; "{{{"; "}}}"; "#if a"; "/if a"; "/if"; "#each b"; "/each"; "#unless a";
              "else"; "!"; "> p"; "a"; "b.c"; "this"; "@index"; "@"; "."; " "; "\n"; "\000"; "\xff"; "한" ])))

let context = `Assoc [ ("a", `Bool true); ("b", `List [ `Int 1; `Assoc [ ("c", `String "{{a}}") ] ]) ]

let contains_double_brace text = List.length (Str.split_delim (Str.regexp_string "{{") text) > 1

let prop_any_text =
  QCheck2.Test.make ~name:"any text is a template or an error with a position" ~count:20_000
    ~print:(Printf.sprintf "%S") gen_text
    (fun text ->
      match Template.parse text with
      | Ok template ->
        let rendered = Template.render context template in
        contains_double_brace text || String.equal rendered text
      | Error { line; column; reason = _ } ->
        let lines = String.split_on_char '\n' text in
        (* A tag starts on the line, not after it. *)
        line >= 1 && column >= 1 && line <= List.length lines
        && column <= String.length (List.nth lines (line - 1)))

(* {1 Placeholders} *)

let placeholder = Str.regexp "{{\\([^{}]*\\)}}"

let test_text_and_args ~name law =
  let gen_args = QCheck2.Gen.(list_size (int_range 0 3) (pair (one_of [ "a"; "b.c"; "else"; "" ]) gen_text)) in
  QCheck2.Test.make ~name ~count:20_000
    ~print:QCheck2.Print.(pair string (list (pair string string)))
    QCheck2.Gen.(pair gen_text gen_args)
    (fun (text, args) -> law text args)

let prop_interpolate =
  test_text_and_args ~name:"interpolate replaces like a regular expression" (fun text args ->
    let value matched =
      let name = String.trim (Str.matched_group 1 matched) in
      Option.value (List.assoc_opt name args) ~default:(Str.matched_string matched)
    in
    String.equal (Str.global_substitute placeholder value text) (Template.interpolate text args))

let prop_translation =
  test_text_and_args ~name:"a translation reads like interpolate, or is refused" (fun text args ->
    let is_unclosed = contains_double_brace (Str.global_replace placeholder "x" text) in
    match I18n.add_translations "en" [ ("text", text) ] (I18n.create ()) with
    | exception Invalid_argument _ -> is_unclosed
    | catalogue ->
      (not is_unclosed)
      && String.equal (Template.interpolate text args) (I18n.translate catalogue ~locale:"en" ~args "text"))

let () =
  Alcotest.run "Template_qcheck"
    [ ("template", List.map QCheck_alcotest.to_alcotest [ prop_parse_and_render; prop_any_text ]);
      ("placeholders", List.map QCheck_alcotest.to_alcotest [ prop_interpolate; prop_translation ]) ]
