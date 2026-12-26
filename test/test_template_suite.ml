(** Template tests *)

open Alcotest
open Test_helpers
module Template = Kirin.Template

exception Timed_out

(* Wall-clock limit for renders that never end on a regression, so the test
   fails instead of hanging the suite. A SIGALRM handler is used because the
   render is CPU-bound and never yields. The renders take milliseconds; the
   limit is long because a busy machine can stop a process for seconds. *)
let hang_guard_seconds = 60

let with_timeout f =
  let previous =
    Sys.signal Sys.sigalrm (Sys.Signal_handle (fun _ -> raise Timed_out))
  in
  let restore () =
    ignore (Unix.alarm 0);
    Sys.set_signal Sys.sigalrm previous
  in
  match
    Fun.protect ~finally:restore (fun () ->
      ignore (Unix.alarm hang_guard_seconds);
      f ())
  with
  | v -> v
  | exception Timed_out -> failf "did not finish within %d s" hang_guard_seconds

let parse text =
  match Template.parse text with
  | Ok template -> template
  | Error error -> failf "%S was refused: %s" text (Template.error_to_string error)

let render ?partials values text =
  Kirin.Template.render ?partials (Kirin.Template.context_of values) (parse text)

let yes = `Bool true
let no = `Bool false
let strings items = `List (List.map (fun item -> `String item) items)

(* {1 The documented syntax} *)

let test_template_simple_var () =
  let ctx = Kirin.Template.context [("name", "World")] in
  let result = Kirin.Template.render ctx (parse "Hello, {{name}}!") in
  check string "simple var" "Hello, World!" result

let test_template_html_escape () =
  check string "escaped" "&lt;script&gt;alert(&#x27;xss&#x27;)&lt;/script&gt;"
    (render [("html", `String "<script>alert('xss')</script>")] "{{html}}");
  check string "attribute" {|<a title="&quot;x&quot; &amp; y">|}
    (render [("t", `String {|"x" & y|})] {|<a title="{{t}}">|})

(* The adapters for Solid and Svelte write titles and error pages with it, too. *)
let test_html_escape_function () =
  check string "the characters of HTML"
    "&lt;a title=&quot;x&quot; id=&#x27;y&#x27;&gt;R&amp;D&lt;/a&gt;"
    (Kirin.Template.html_escape {|<a title="x" id='y'>R&D</a>|});
  check string "text that is escaped already" "&amp;lt;" (Kirin.Template.html_escape "&lt;");
  check string "all others stay" "이름 = `a/b`\n" (Kirin.Template.html_escape "이름 = `a/b`\n")

let test_template_raw_var () =
  check string "raw" "<b>bold</b>" (render [("html", `String "<b>bold</b>")] "{{{html}}}")

let test_template_if_true () =
  check string "if true" "visible" (render [("show", yes)] "{{#if show}}visible{{/if show}}")

let test_template_if_false () =
  check string "if false" "" (render [("show", no)] "{{#if show}}visible{{/if show}}")

let test_template_if_else () =
  check string "if else" "Login"
    (render [("logged_in", no)] "{{#if logged_in}}Welcome{{else}}Login{{/if logged_in}}")

let test_template_unless () =
  check string "unless null" "OK" (render [("error", `Null)] "{{#unless error}}OK{{/unless error}}")

let test_template_each () =
  check string "each" "abc"
    (render [("items", strings ["a"; "b"; "c"])] "{{#each items}}{{this}}{{/each items}}")

let users =
  ("users", `List [ `Assoc [("name", `String "Alice")]; `Assoc [("name", `String "Bob")] ])

let test_template_each_objects () =
  check string "each objects" "Alice Bob " (render [users] "{{#each users}}{{name}} {{/each users}}")

let test_template_each_position () =
  check string "first, index and last" "[0:Alice 1:Bob]"
    (render [users]
       "{{#each users}}{{#if @first}}[{{/if @first}}{{@index}}:{{name}}\
        {{#if @last}}]{{else}} {{/if @last}}{{/each users}}")

let test_template_dot_notation () =
  let user = `Assoc [("profile", `Assoc [("name", `String "John")])] in
  check string "dot notation" "John" (render [("user", user)] "{{user.profile.name}}")

let test_template_html_response () =
  let ctx = Kirin.Template.context [("title", "Test")] in
  let resp = Kirin.Template.html ctx (parse "<h1>{{title}}</h1>") in
  check string "body" "<h1>Test</h1>" (response_body_to_string (Kirin.Response.body resp));
  check (option string) "content-type" (Some "text/html; charset=utf-8")
    (Kirin.Response.header "content-type" resp)

(* {1 Mistakes} *)

let error =
  testable
    (fun ppf error -> Format.pp_print_string ppf (Template.error_to_string error))
    ( = )

let check_refused text line column reason =
  match Template.parse text with
  | Ok _ -> failf "%S was accepted" text
  | Error found -> check error text { Template.line; column; reason } found

let test_template_refuses_open_sections () =
  check_refused "a\n b{{#if x}}c" 2 3 (Section_without_end "if x");
  check_refused "{{#each a}}{{#if x}}{{/if x}}" 1 1 (Section_without_end "each a");
  check_refused "a{{/if x}}" 1 2 (End_without_section "if x");
  check_refused "{{/if}}" 1 1 (End_without_section "if");
  check_refused "{{#if a}}{{#if b}}{{/if a}}{{/if b}}" 1 19
    (Wrong_end { expected = "if b"; found = "if a" });
  check_refused "{{#if a}}\n{{/each a}}" 2 1 (Wrong_end { expected = "if a"; found = "each a" })

let test_template_refuses_lost_else () =
  check_refused "a{{else}}b" 1 2 Else_without_section;
  check_refused "{{#if a}}1{{else}}2{{else}}3{{/if a}}" 1 20 (Second_else "if a");
  check_refused "{{#if a}}{{/if a}}{{else}}" 1 19 Else_without_section

let test_template_refuses_open_tags () =
  (* The column counts characters: each Korean letter has three bytes. *)
  check_refused "이름: {{name" 1 5 Unterminated_tag;
  check_refused "{{name}" 1 1 Unterminated_tag;
  check_refused "{{name\n{{other}}" 1 1 Unterminated_tag;
  check_refused "{{{name}}" 1 1 Unterminated_tag;
  check_refused "{{! never closed }" 1 1 Unterminated_tag

let test_template_refuses_unknown_tags () =
  List.iter
    (fun tag -> check_refused (Printf.sprintf "ab{{%s}}" tag) 1 3 (Unknown_tag tag))
    [ "#iff admin"; "#if"; "#if a b"; "#user"; "/user"; "^user"; "&user"; "else if admin";
      "first name"; "@idx"; "@index.a"; "a..b"; ".a"; "."; ""; ">"; "> a b"; "{first name}" ]

let test_template_refuses_lost_comments () =
  check_refused "a\n <p>{{! <b>{{name}}</b> }}</p>" 2 5 Tag_in_comment;
  check_refused "a{{! {{#if x }}b" 1 2 Tag_in_comment;
  check_refused "{{! {{{name}}} }}" 1 1 Tag_in_comment;
  check_refused "a{{!-- <b>{{name}}</b> }}" 1 2 Unterminated_comment;
  check_refused "{{!-- note }} {{! other }}" 1 1 Unterminated_comment;
  check_refused "{{!-- note -- }}" 1 1 Unterminated_comment

(* A web page or the key Option-Space of a Mac puts them into a template. *)
let test_template_refuses_invisible_characters () =
  List.iter
    (fun (text, column, code) ->
      check_refused text 1 column (Invisible_character (Uchar.of_int code)))
    [ ("a{{\u{a0}name}}", 2, 0xa0); ("{{{name\u{200b}}}}", 1, 0x200b); ("{{na\u{2060}me}}", 1, 0x2060);
      ("{{#if\u{3000}a}}{{/if}}", 1, 0x3000); ("{{#if a}}{{else\u{2028}}}{{/if}}", 10, 0x2028);
      ("{{>\u{feff}head}}", 1, 0xfeff); ("{{user.\u{2009}name}}", 1, 0x2009) ];
  let name_with code =
    let name = Buffer.create 8 in
    Buffer.add_string name "a";
    Buffer.add_utf_8_uchar name (Uchar.of_int code);
    Buffer.contents name
  in
  List.iter
    (fun code ->
      check_refused ("{{" ^ name_with code ^ "}}") 1 1 (Invisible_character (Uchar.of_int code)))
    ([ 0x85; 0xa0; 0x1680; 0x2028; 0x2029; 0x202f; 0x205f; 0x2060; 0x3000; 0xfeff ]
     @ List.init 12 (fun i -> 0x2000 + i));
  let joined = "می\u{200c}روم" in
  check string "a joiner is a part of Persian words" "x" (render [(joined, `String "x")] ("{{" ^ joined ^ "}}"));
  check string "outside of a tag" "\u{a0}x\u{200b}" (render [("a", `String "x")] "\u{a0}{{a}}\u{200b}{{!\u{a0}}}")

let test_template_parse_exn () =
  check string "parsed" "hi" (Template.render Template.empty_context (Template.parse_exn "hi"));
  check_raises "refused"
    (Invalid_argument "Template.parse_exn: line 1, column 1: {{#if admin}} has no {{/if admin}}")
    (fun () -> ignore (Template.parse_exn "{{#if admin}}SECRET"))

(* {1 Tags} *)

let test_template_end_without_name () =
  let hidden = render [("admin", no)] in
  check string "if" "[]" (hidden "[{{#if admin}}SECRET{{/if}}]");
  check string "nested" "[AC]"
    (render [("a", yes); ("b", no)] "[{{#if a}}A{{#if b}}B{{/if}}C{{/if}}]");
  check string "each" "ab" (render [("xs", strings ["a"; "b"])] "{{#each xs}}{{this}}{{/each}}")

let test_template_spaces_in_tags () =
  let hidden = render [("admin", no)] in
  check string "around the tag" "[]" (hidden "[{{ #if admin }}SECRET{{ /if admin }}]");
  check string "between the words" "[]" (hidden "[{{#if  admin}}SECRET{{/if\tadmin}}]");
  check string "after the sign" "[]" (hidden "[{{# if admin}}SECRET{{/ if admin}}]");
  check string "line breaks" "[]" (hidden "[{{\n#if\nadmin\n}}SECRET{{/if}}]");
  check string "else" "guest" (hidden "{{#if admin}}SECRET{{ else }}guest{{/if}}");
  check string "values" "<b>&lt;b&gt;" (render [("x", `String "<b>")] "{{{ x }}}{{\tx\n}}");
  check string "comment" "ab" (hidden "a{{ ! nothing }}b")

(* Files from Windows. *)
let test_template_crlf () =
  check string "inside of a tag" "a\r\nb"
    (render [("admin", yes); ("x", `String "a")] "{{#if\r\n  admin\r\n}}{{\r\nx\r\n}}\r\nb{{/if\r\n}}");
  check_refused "a\r\nb\r\n c{{name}" 3 3 Unterminated_tag

let test_template_comments () =
  List.iter
    (fun text -> check string text "ab" (render [("name", `String "SECRET")] text))
    [ "a{{! nothing }}b"; "a{{!}}b"; "a{{! uses } and { inside }}b"; "a{{! -- }}b";
      "a{{!-- nothing --}}b"; "a{{!-- <p>{{name}}</p> --}}b"; "a{{!-- {{#if x}} {{{y}} {{! z }} --}}b";
      "a{{ !-- {{name}} --}}b"; "a{{!--{{name}}--}}b"; "a{{!-- - -- }} --}}b"; "a{{!----}}b"; "a{{!--}}b";
      "a{{!-- {{name}} --}}{{!-- {{name}} --}}b" ]

let test_template_byte_order_mark () =
  let mark = "\u{feff}" in
  let partials name = if name = "head" then Some (parse (mark ^ "<title>{{t}}</title>")) else None in
  check string "in a page and in a partial" "<head><title>T</title></head>"
    (render ~partials [("t", `String "T")] (mark ^ "<head>{{> head}}</head>"));
  check string "one, at the start" (mark ^ "a" ^ mark) (render [] (mark ^ mark ^ "a" ^ mark));
  check_refused (mark ^ "{{#if a}}") 1 1 (Section_without_end "if a")

let test_template_text_with_braces () =
  let unchanged text = check string text text (render [] text) in
  unchanged "a { b } c";
  unchanged "@media print{a{color:red}}";
  unchanged "{";
  unchanged "}}";
  check string "a value between braces" {|{"n":{"m":1}}|} (render [("n", `Int 1)] {|{"n":{"m":{{n}}}}|});
  check string "spaces and lines stay" " \n 1\t\n" (render [("n", `Int 1)] " \n {{n}}\t\n");
  check string "a value that looks like a tag" "{{n}}" (render [("n", `String "{{n}}")] "{{n}}")

let test_template_nested_sections () =
  let both = "{{#if a}}{{#if b}}1{{else}}2{{/if b}}{{else}}3{{/if a}}" in
  let inner = "{{#if a}}{{#if b}}1{{else}}2{{/if b}}{{/if a}}" in
  List.iter
    (fun (a, b, with_both, with_inner) ->
      let values = [("a", `Bool a); ("b", `Bool b)] in
      let name = Printf.sprintf "a=%b b=%b" a b in
      check string ("else in both, " ^ name) with_both (render values both);
      check string ("else in the inner one, " ^ name) with_inner (render values inner))
    [ (true, true, "1", "1"); (true, false, "2", "2"); (false, true, "3", ""); (false, false, "3", "") ];
  check string "a name that starts like the outer one" "[]"
    (render [("user", no); ("user_admin", no)]
       "[{{#if user}}PRIVATE {{#if user_admin}}ADMIN{{/if user_admin}}{{/if user}}]");
  check string "each items in each item" "(pq)()"
    (render
       [("item", `List [ `Assoc [("items", strings ["p"; "q"])]; `Assoc [("items", `List [])] ])]
       "{{#each item}}({{#each items}}{{this}}{{/each items}}){{/each item}}")

let test_template_else_in_every_section () =
  let unless = "{{#unless x}}A{{else}}B{{/unless x}}" in
  check string "unless false" "A" (render [("x", no)] unless);
  check string "unless true" "B" (render [("x", yes)] unless);
  let each = "{{#each xs}}{{this}}{{else}}none{{/each xs}}" in
  check string "each with items" "pq" (render [("xs", strings ["p"; "q"])] each);
  check string "each without items" "none" (render [("xs", `List [])] each);
  check string "each without a list" "none" (render [] each);
  check string "each over an object" "none" (render [("xs", `Assoc [("a", yes)])] each)

(* {1 Names and values} *)

let test_template_names () =
  List.iter
    (fun name ->
      check string name "x x" (render [(name, `String "x")] (Printf.sprintf "{{%s}} {{{%s}}}" name name));
      check string ("a field " ^ name) "x"
        (render [("a", `Assoc [(name, `String "x")])] (Printf.sprintf "{{a.%s}}" name)))
    [ "user-name"; "user_name"; "og:title"; "$price"; "new?"; "이름"; "é"; "h1"; "404" ]

let test_template_nested_values () =
  check string "an object and a list" "[object] [array] [array]"
    (render [("o", `Assoc [("a", yes)]); ("xs", strings ["a"]); ("none", `List [])] "{{o}} {{xs}} {{{none}}}");
  check string "the place of an item outside of each" "[] no no"
    (render []
       "[{{@index}}] {{#if @first}}yes{{else}}no{{/if}} {{#if @last}}yes{{else}}no{{/if}}")

let test_template_outer_names () =
  let items = `List [ `Assoc [("id", `Int 7)]; `Assoc [("id", `Int 8); ("base", `String "/sale")] ] in
  check string "the item first, then the context" "/shop/7 /sale/8 "
    (render [("base", `String "/shop"); ("items", items)]
       "{{#each items}}{{base}}/{{id}} {{/each items}}");
  check string "two loops out" "x:a x:b "
    (render [("x", `String "x"); ("rows", `List [strings ["a"; "b"]])]
       "{{#each rows}}{{#each this}}{{x}}:{{this}} {{/each}}{{/each}}");
  check string "null in the item is found" "[]"
    (render [("name", `String "outer"); ("items", `List [ `Assoc [("name", `Null)] ])]
       "{{#each items}}[{{name}}]{{/each}}");
  check string "only the first part looks further out" "[]"
    (render [ ("user", `Assoc [("name", `String "outer")]);
              ("items", `List [ `Assoc [("user", `Assoc [])] ]) ]
       "{{#each items}}[{{user.name}}]{{/each}}");
  check string "index of the inner loop" "0.0 0.1 1.0 "
    (render [("rows", `List [ `Assoc [("n", `Int 0); ("xs", strings ["a"; "b"])];
                              `Assoc [("n", `Int 1); ("xs", strings ["c"])] ])]
       "{{#each rows}}{{#each xs}}{{n}}.{{@index}} {{/each}}{{/each}}")

let test_template_this () =
  check string "a field of the item" "Alice Bob " (render [users] "{{#each users}}{{this.name}} {{/each}}");
  check string "does not look further out" "[]"
    (render [("name", `String "outer"); ("items", `List [ `Assoc [] ])]
       "{{#each items}}[{{this.name}}]{{/each}}");
  check string "outside of each" "Alice" (render [("name", `String "Alice")] "{{this.name}}");
  check string "a context that is no object" "a" (Template.render (`String "a") (parse "{{this}}"))

let test_template_numbers () =
  List.iter
    (fun (number, expected) -> check string expected expected (render [("n", number)] "{{n}}"))
    [ (`Float 10.0, "10"); (`Float 19.99, "19.99"); (`Float (-0.5), "-0.5"); (`Float 0.0, "0");
      (`Float (-0.0), "0"); (`Float 0.1, "0.1"); (`Float (0.1 +. 0.2), "0.30000000000000004");
      (`Float 12345678901234.0, "12345678901234"); (`Float 1234567890123.45, "1234567890123.45");
      (`Float 1e15, "1000000000000000"); (`Float 1e22, "10000000000000000000000");
      (`Float 0.000001, "0.000001"); (`Float 1.5e-7, "0.00000015"); (`Float 100.0, "100");
      (* The smallest and the largest one. *)
      (`Float 5e-324, "0." ^ String.make 323 '0' ^ "5");
      (`Float Float.max_float, "17976931348623157" ^ String.make 292 '0');
      (`Float Float.nan, "nan"); (`Float Float.neg_infinity, "-inf");
      (`Int (-3), "-3"); (`Intlit "12345678901234567890", "12345678901234567890") ]

(* The annotations are part of the test: a JSON value from outside has the
   type [Yojson.Safe.t]. *)
let test_template_context_type () =
  let parsed : Yojson.Safe.t = Yojson.Safe.from_string {|{"id": 12345678901234567890, "xs": [1, 2.50]}|} in
  let text = "{{id}}:{{#each xs}} {{this}}{{/each}}" in
  check string "Template.render" "12345678901234567890: 1 2.5" (Template.render parsed (parse text));
  let context : Kirin.Template.context = parsed in
  check string "template_render" "12345678901234567890: 1 2.5"
    (Kirin.Template.render context (parse text))

let test_template_false_values () =
  let shown value = render [("x", value)] "{{#if x}}yes{{else}}no{{/if}}" in
  List.iter
    (fun (name, value) -> check string name "no" (shown value))
    [ ("null", `Null); ("false", no); ("0", `Int 0); ("0.0", `Float 0.0); ("empty string", `String "");
      ("empty list", `List []) ];
  List.iter
    (fun (name, value) -> check string name "yes" (shown value))
    [ ("true", yes); ("1", `Int 1); ("0.5", `Float 0.5); ("a string", `String "0");
      ("a list", `List [`Null]); ("an object", `Assoc []) ];
  check string "not in the context" "no" (render [] "{{#if x}}yes{{else}}no{{/if}}")

(* {1 Cost} *)

let test_template_each_walks_the_list_once () =
  (* A second walk per row, such as [List.length], makes 100 times the work of
     10 times the rows: more than 20 s of CPU for this many. CPU time is used
     because it does not depend on what else the machine does. *)
  let rows = 100_000 in
  let context = Template.context_of [("xs", `List (List.init rows (fun i -> `Int i)))] in
  let template = parse "{{#each xs}}{{#if @last}}{{@index}}{{/if}}{{/each}}" in
  let before = Sys.time () in
  let result = with_timeout (fun () -> Template.render context template) in
  let seconds = Sys.time () -. before in
  check string "the last row" (string_of_int (rows - 1)) result;
  if seconds > 3.0 then failf "%d rows took %.1f s of CPU" rows seconds

(* {1 Partials} *)

(* Cyclic-partial guard regression tests. The cap stops a partial
   resolver cycle from blowing the OCaml call stack. Without the cap,
   [test_template_partial_cycle_terminates] below would stack-overflow
   the test process instead of producing a string. *)

let partials_of list =
  let parsed = List.map (fun (name, text) -> (name, parse text)) list in
  fun name -> List.assoc_opt name parsed

let test_template_partial_resolves_normal () =
  (* Non-cyclic partials still work — sanity / non-regression. *)
  let partials = partials_of [("greeting", "Hello, {{name}}!")] in
  check string "partial expanded" "<p>Hello, world!</p>"
    (render ~partials [("name", `String "world")] "<p>{{> greeting}}</p>");
  check string "in a row" "Hello, Alice!Hello, Bob!"
    (render ~partials [users] "{{#each users}}{{> greeting}}{{/each users}}");
  check string "unknown partial" "[]" (render ~partials [] "[{{> other}}]")

let test_template_partial_tree () =
  let leaf name = `Assoc [("name", `String name)] in
  let node name children = `Assoc [("name", `String name); ("children", `List children)] in
  let partials = partials_of [("node", "({{name}}{{#each this.children}}{{> node}}{{/each}})")] in
  let tree = node "a" [ node "b" [ leaf "c" ]; leaf "d" ] in
  check string "leaves have no children" "(a(b(c))(d))" (Template.render ~partials tree (parse "{{> node}}"))

let test_template_partial_cycle_terminates () =
  (* Self-referential partial. Without the depth cap this stack-overflows. *)
  let partials = partials_of [("loop", "x{{> loop}}")] in
  let out = with_timeout (fun () -> render ~partials [] "{{> loop}}") in
  (* Expansions at depths 0..31 each emit one "x"; the include at depth
     32 (Template.max_partial_depth) renders as "". *)
  check string "one x per allowed level" (String.make 32 'x') out

let test_template_partial_mutual_cycle_terminates () =
  (* Two-step cycle: a -> b -> a -> ... Same depth-based termination. *)
  let partials = partials_of [("a", "A{{> b}}"); ("b", "B{{> a}}")] in
  let out = with_timeout (fun () -> render ~partials [] "{{> a}}") in
  check string "A and B alternate for 32 levels"
    (String.concat "" (List.init 16 (fun _ -> "AB"))) out

let test_template_partial_fan_out_cycle_is_bounded () =
  (* Each expansion includes itself twice. Within depth 32 that is
     2^32 - 1 expansions, so the depth cap alone never finishes. The
     per-render budget (Template.max_partial_expansions) stops
     it, and each expansion that ran emits one "x". *)
  let partials = partials_of [("a", "x{{> a}}{{> a}}")] in
  let out = with_timeout (fun () -> render ~partials [] "{{> a}}") in
  check string "one x per budgeted expansion" (String.make Template.max_partial_expansions 'x') out

(* The lines that [f] logs, as JSON. The logger is not started in these tests, so every line is
   in the file when [f] returns. *)
let log_of f =
  let path = Filename.temp_file "kirin-template" ".log" in
  let channel = open_out path in
  Kirin.Logger.configure ~output:channel ();
  Fun.protect f ~finally:(fun () ->
    Kirin.Logger.configure ~output:stderr ();
    close_out channel);
  let lines = In_channel.with_open_bin path In_channel.input_lines in
  Sys.remove path;
  lines

let test_template_limits_are_logged () =
  let partials = partials_of [("a", "x{{> a}}{{> a}}"); ("loop", "{{> loop}}"); ("b", "b")] in
  let lines text = log_of (fun () -> ignore (with_timeout (fun () -> render ~partials [] text))) in
  let check_lines name parts text =
    let lines = lines text in
    check int (name ^ ": number of lines") (List.length parts) (List.length lines);
    List.iter
      (fun part ->
        if not (List.exists (fun line -> string_contains line part) lines) then
          failf "%s: no line with %S in %s" name part (String.concat "\n" lines))
      parts
  in
  check_lines "within the limits" [] "{{> b}}{{> b}}";
  check_lines "depth" [ {|partial \"loop\" nested deeper than 32|} ] "{{> loop}}{{> loop}}";
  check_lines "depth and number" [ {|partial \"a\" nested deeper than 32|}; "more than 100000 partial expansions" ]
    "{{> a}}{{> loop}}"

(* {1 Domains} *)

let test_template_domains () =
  let page = parse "{{name}}{{> meeting}}{{#each xs}}{{this}}{{name}}{{/each}}" in
  let dash = parse "-" in
  let here = Array.init 2 (fun _ -> Semaphore.Binary.make false) in
  let render_in domain name =
    (* Goes on when the other page is written as far as this one. *)
    let partials _ =
      Semaphore.Binary.release here.(domain);
      Semaphore.Binary.acquire here.(1 - domain);
      Some dash
    in
    Template.render ~partials (Template.context_of [("name", `String name); ("xs", strings ["1"; "2"])]) page
  in
  let other = Domain.spawn (fun () -> render_in 1 "b") in
  let mine = render_in 0 "a" in
  check (pair string string) "each has its own page" ("a-1a2a", "b-1b2b") (mine, Domain.join other)

let test_template_partial_budget_is_per_render () =
  (* The budget resets for every render call, so a render after one
     that ran out still expands its partials. *)
  let partials = partials_of [("a", "x{{> a}}{{> a}}"); ("greeting", "hi")] in
  ignore (with_timeout (fun () -> render ~partials [] "{{> a}}"));
  check string "fresh budget" "hi" (render ~partials [] "{{> greeting}}")

(* {1 Interpolation} *)

let test_template_interpolate () =
  let result = Kirin.Template.interpolate "Hello {{name}}, welcome to {{place}}!"
    [("name", "Alice"); ("place", "Wonderland")] in
  check string "interpolate" "Hello Alice, welcome to Wonderland!" result

let test_template_interpolate_once () =
  let interpolate text args = with_timeout (fun () -> Kirin.Template.interpolate text args) in
  check string "a value that is its own placeholder" "Hello {{name}}"
    (interpolate "Hello {{name}}" [("name", "{{name}}")]);
  check string "a value that grows" "Hello x{{name}}"
    (interpolate "Hello {{name}}" [("name", "x{{name}}")]);
  check string "a value that names another" "{{b}} {{a}}"
    (interpolate "{{a}} {{b}}" [("a", "{{b}}"); ("b", "{{a}}")]);
  check string "a value and the text after it" "{{b}}" (interpolate "{{a}}b}}" [("a", "{{"); ("b", "B")])

let test_template_interpolate_text () =
  let interpolate = Kirin.Template.interpolate in
  check string "spaces inside the braces" "a a" (interpolate "{{ x }} {{x }}" [("x", "a")]);
  check string "a name without a value stays" "{{y}} a {{ y }}" (interpolate "{{y}} {{x}} {{ y }}" [("x", "a")]);
  check string "other braces stay" "{ { {{ a } }} {a}" (interpolate "{ { {{ {{x}} } }} {{{x}}}" [("x", "a")]);
  check string "nothing to replace" "" (interpolate "" [("x", "a")]);
  check string "not escaped" "<b>" (interpolate "{{x}}" [("x", "<b>")])

let tests = [
  test_case "simple variable" `Quick test_template_simple_var;
  test_case "html escape" `Quick test_template_html_escape;
  test_case "html_escape" `Quick test_html_escape_function;
  test_case "raw variable" `Quick test_template_raw_var;
  test_case "if true" `Quick test_template_if_true;
  test_case "if false" `Quick test_template_if_false;
  test_case "if else" `Quick test_template_if_else;
  test_case "unless" `Quick test_template_unless;
  test_case "each" `Quick test_template_each;
  test_case "each objects" `Quick test_template_each_objects;
  test_case "each position" `Quick test_template_each_position;
  test_case "dot notation" `Quick test_template_dot_notation;
  test_case "html response" `Quick test_template_html_response;
  test_case "refuses sections that do not close" `Quick test_template_refuses_open_sections;
  test_case "refuses a lost else" `Quick test_template_refuses_lost_else;
  test_case "refuses tags that do not close" `Quick test_template_refuses_open_tags;
  test_case "refuses unknown tags" `Quick test_template_refuses_unknown_tags;
  test_case "refuses lost comments" `Quick test_template_refuses_lost_comments;
  test_case "refuses invisible characters" `Quick test_template_refuses_invisible_characters;
  test_case "parse_exn raises Invalid_argument" `Quick test_template_parse_exn;
  test_case "end tag without the name" `Quick test_template_end_without_name;
  test_case "spaces inside the braces" `Quick test_template_spaces_in_tags;
  test_case "line breaks of Windows" `Quick test_template_crlf;
  test_case "comments" `Quick test_template_comments;
  test_case "byte order mark" `Quick test_template_byte_order_mark;
  test_case "text with braces" `Quick test_template_text_with_braces;
  test_case "nested sections" `Quick test_template_nested_sections;
  test_case "else in every section" `Quick test_template_else_in_every_section;
  test_case "characters of names" `Quick test_template_names;
  test_case "names from outside of each" `Quick test_template_outer_names;
  test_case "this" `Quick test_template_this;
  test_case "objects, lists and places" `Quick test_template_nested_values;
  test_case "numbers" `Quick test_template_numbers;
  test_case "context is Yojson.Safe.t" `Quick test_template_context_type;
  test_case "false values" `Quick test_template_false_values;
  test_case "each walks the list once" `Quick test_template_each_walks_the_list_once;
  test_case "partial resolves normally" `Quick test_template_partial_resolves_normal;
  test_case "partial that prints a tree" `Quick test_template_partial_tree;
  test_case "self-cycle terminates" `Quick test_template_partial_cycle_terminates;
  test_case "mutual cycle terminates" `Quick test_template_partial_mutual_cycle_terminates;
  test_case "fan-out cycle is bounded" `Quick test_template_partial_fan_out_cycle_is_bounded;
  test_case "partial budget is per render" `Quick test_template_partial_budget_is_per_render;
  test_case "limits are logged once" `Quick test_template_limits_are_logged;
  test_case "two domains render one template" `Quick test_template_domains;
  test_case "interpolate" `Quick test_template_interpolate;
  test_case "interpolate never reads a value" `Quick test_template_interpolate_once;
  test_case "interpolate keeps the rest" `Quick test_template_interpolate_text;
]
