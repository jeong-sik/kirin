(** [Kirin.Html]: whatever a text contains, a browser reads it as that text. *)

open Alcotest
module Html = Kirin.Html
module Markup = Test_markup

type token = Markup.token =
  | Doctype of string
  | Start of string * (string * string) list
  | End of string
  | Text of string

let tokens = list (testable Markup.pp ( = ))
let read ?scripting html = Markup.read ?scripting (Html.to_string html)

let refused what make =
  match make () with
  | _ -> failf "%s is accepted" what
  | exception Invalid_argument _ -> ()

(* {1 Random trees} *)

type attribute = { name : string; value : string }

type tree =
  | Words of string
  | Group of tree list
  | Element of { name : string; attributes : attribute list; content : tree list }
  | Without_end_tag of { name : string; attributes : attribute list }
  | With_text_only of { name : string; attributes : attribute list; content : string }

let elements =
  Html.[
      "a", a; "p", p; "pre", pre; "td", td; "option", option; "button", button; "template", template;
      "x-seat", element "x-seat" ]

let without_end_tag = Html.[ "br", br; "img", img; "input", input ]
let with_text_only = Html.[ "title", title; "textarea", textarea ]

let attributes =
  Html.[
      "title", a_title; "value", a_value; "alt", a_alt; "class", a_class; "content", a_content;
      "data-x", a_data "x"; "aria-label", a_aria "label"; "@click.once", attribute "@click.once";
      "TITLE", attribute "TITLE"; "Class", attribute "Class" ]

let attribute { name; value } = (List.assoc name attributes) value

let rec html = function
  | Words text -> Html.text text
  | Group trees -> Html.concat (List.map html trees)
  | Element { name; attributes; content } ->
    (List.assoc name elements) (List.map attribute attributes) (List.map html content)
  | Without_end_tag { name; attributes } ->
    (List.assoc name without_end_tag) (List.map attribute attributes)
  | With_text_only { name; attributes; content } ->
    (List.assoc name with_text_only) (List.map attribute attributes) content

(* {2 What a browser has to read} *)

(* All of a text, but for a NUL, which HTML cannot have. *)
let arrives text = String.concat "\u{FFFD}" (String.split_on_char '\000' text)

(* One value for each name: the last one, and all of them for classes. *)
let expected_attributes attributes =
  let given = List.map (fun { name; value } -> (String.lowercase_ascii name, value)) attributes in
  let value name =
    let values = List.filter_map (fun (n, v) -> if n = name then Some v else None) given in
    if name = "class" then String.concat " " values else List.nth values (List.length values - 1)
  in
  List.map
    (fun name -> (name, arrives (value name)))
    (List.sort_uniq String.compare (List.map fst given))

let rec expected = function
  | Words text -> [ Text text ]
  | Group trees -> List.concat_map expected trees
  | Element { name; attributes; content } ->
    (Start (name, expected_attributes attributes) :: List.concat_map expected content) @ [ End name ]
  | Without_end_tag { name; attributes } -> [ Start (name, expected_attributes attributes) ]
  | With_text_only { name; attributes; content } ->
    [ Start (name, expected_attributes attributes); Text content; End name ]

(* Texts beside each other are one text for the browser, and an empty one is none. *)
let rec one_text = function
  | Text first :: Text second :: rest -> one_text (Text (first ^ second) :: rest)
  | Text "" :: rest -> one_text rest
  | Text text :: rest -> Text (arrives text) :: one_text rest
  | token :: rest -> token :: one_text rest
  | [] -> []

let sorted_attributes =
  List.map (function
    | Start (name, attributes) -> Start (name, List.sort compare attributes)
    | (Doctype _ | End _ | Text _) as token -> token)

(* {2 Generators} *)

let one_of values = QCheck2.Gen.(oneof (List.map return values))

(* Pieces of markup, and what is special in some place of a page. *)
let gen_text =
  QCheck2.Gen.(
    map (String.concat "")
      (list_size (int_range 0 6)
         (one_of
            [ "<"; ">"; "&"; "\""; "'"; "`"; "="; "/"; ";"; "#"; " "; "\t"; "\n"; "\r"; "\r\n"; "\000"; "\\";
              "a"; "Z9"; "가"; "\u{1F3C0}"; "\u{2028}"; "&amp;"; "&lt"; "&#60;"; "&quot;"; "<!--"; "-->";
              "]]>"; "</"; "</p>"; "</title>"; "</textarea>"; "</noscript>"; "</script>"; "<script>";
              "<img src=x onerror=x>"; "\" onclick=\"x" ])))

let gen_attributes =
  QCheck2.Gen.(
    list_size (int_range 0 4)
      (map2 (fun (name, _) value -> { name; value }) (one_of attributes) gen_text))

let gen_leaf =
  QCheck2.Gen.(
    oneof
      [ map (fun text -> Words text) gen_text;
        map2 (fun (name, _) attributes -> Without_end_tag { name; attributes })
          (one_of without_end_tag) gen_attributes;
        map3 (fun (name, _) attributes content -> With_text_only { name; attributes; content })
          (one_of with_text_only) gen_attributes gen_text ])

let gen_tree =
  QCheck2.Gen.(
    sized_size (int_range 0 4)
      (fix (fun self depth ->
         if depth = 0 then gen_leaf
         else
           let trees = list_size (int_range 0 3) (self (depth - 1)) in
           oneof
             [ gen_leaf;
               map (fun trees -> Group trees) trees;
               map3 (fun (name, _) attributes content -> Element { name; attributes; content })
                 (one_of elements) gen_attributes trees ])))

let gen_trees = QCheck2.Gen.(list_size (int_range 1 4) gen_tree)
let print trees = Html.to_string (Html.concat (List.map html trees))

let same_tokens expected found =
  if expected = found then true
  else
    QCheck2.Test.fail_reportf "expected %a@.found    %a"
      Format.(pp_print_list ~pp_sep:pp_print_space Markup.pp) expected
      Format.(pp_print_list ~pp_sep:pp_print_space Markup.pp) found

let prop_tokens =
  QCheck2.Test.make ~name:"a browser reads the elements, attributes and texts of the tree"
    ~count:10_000 ~print gen_trees (fun trees ->
      same_tokens
        (one_text (List.concat_map expected trees))
        (sorted_attributes (read (Html.concat (List.map html trees)))))

(* A browser that runs scripts reads all of [noscript] as one text, up to its end tag. An end
   tag in a text or in a value would let the rest of it out. *)
let prop_noscript =
  QCheck2.Test.make ~name:"nothing gets out of noscript" ~count:10_000 ~print gen_trees (fun trees ->
    let content = List.map html trees in
    same_tokens
      (one_text
         [ Start ("noscript", []); Text (Html.to_string (Html.concat content)); End "noscript"; Text "." ])
      (read ~scripting:true (Html.concat [ Html.noscript [] content; Html.text "." ])))

(* {1 Data for scripts} *)

let gen_json : Yojson.Safe.t QCheck2.Gen.t =
  QCheck2.Gen.(
    sized_size (int_range 0 3)
      (fix (fun self depth ->
         let leaf =
           oneof
             [ map (fun text -> `String text) gen_text; map (fun n -> `Int n) (int_range (-5) 1000); return `Null;
               map (fun b -> `Bool b) bool ]
         in
         if depth = 0 then leaf
         else
           oneof
             [ leaf;
               map (fun values -> `List values) (list_size (int_range 0 3) (self (depth - 1)));
               map (fun fields -> `Assoc fields)
                 (list_size (int_range 0 3) (pair gen_text (self (depth - 1)))) ])))

let prop_json_script =
  QCheck2.Test.make ~name:"a script gets the value, and nothing of it gets out" ~count:10_000
    ~print:(fun value -> Yojson.Safe.to_string value)
    gen_json
    (fun value ->
      match read (Html.json_script [ Html.a_id "seats" ] value) with
      | [ Start ("script", attributes); Text text; End "script" ] ->
        List.sort compare attributes = [ ("id", "seats"); ("type", "application/json") ]
        && Kirin.Json.parse text = Ok value
      | found ->
        QCheck2.Test.fail_reportf "found %a"
          Format.(pp_print_list ~pp_sep:pp_print_space Markup.pp) found)

let test_scripts () =
  check tokens "another type of data"
    [ Start ("script", [ ("type", "application/ld+json") ]); Text "{}"; End "script" ]
    (read (Html.json_script [ Html.a_type "application/ld+json" ] (`Assoc [])));
  let program = "if (a < b && c) { f('<script>', \"&amp;\", '</ script>', '<!-') }" in
  check tokens "a program is as it was"
    [ Start ("script", [ ("nonce", "x") ]); Text program; End "script" ]
    (read (Html.inline_script [ Html.a_nonce "x" ] program));
  check string "and its text too, for a hash of it"
    ("<script>" ^ program ^ "</script>")
    (Html.to_string (Html.inline_script [] program));
  let css = "a > b::after { content: '<!-- </script>' }" in
  check tokens "a style sheet is as it was"
    [ Start ("style", []); Text css; End "style" ]
    (read (Html.style [] css));
  List.iter
    (fun program -> refused program (fun () -> Html.inline_script [] program))
    [ "</script>"; "x('</SCRIPT >')"; "</script"; "a <!-- b"; "<</script" ];
  List.iter (fun css -> refused css (fun () -> Html.style [] css)) [ "</style>"; "a{}</STYLE"; "<</style" ]

(* {1 Texts} *)

let test_texts () =
  let written what expected html = check string what expected (Html.to_string html) in
  written "a text" "&lt;b&gt; &amp;amp; &quot;it&#x27;s&quot;" (Html.text "<b> &amp; \"it's\"");
  written "a line of a form" "a&#13;\nb" (Html.text "a\r\nb");
  written "a format" "2 of &lt;3&gt;" (Html.textf "%d of <%s>" 2 "3");
  written "HTML as it is" "<b>&amp;</b>" (Html.raw "<b>&amp;</b>");
  written "nothing" "" Html.empty;
  written "one after the other, without anything between them" "a<br>b"
    Html.(concat [ text "a"; empty; br []; text "b" ])

(* Browsers drop a line feed that comes directly after these start tags. *)
let test_first_line_break () =
  List.iter
    (fun text ->
      let content = match text with "" -> [] | text -> [ Text text ] in
      let expected name = (Start (name, []) :: content) @ [ End name ] in
      let what = Printf.sprintf "%S" text in
      check tokens what (expected "textarea") (read (Html.textarea [] text));
      check tokens what (expected "pre") (read (Html.pre [] [ Html.empty; Html.text text ])))
    [ ""; "a"; "\n"; "\na"; "\n\na"; "\r\na"; "\ra"; " \na" ]

(* {1 Attributes} *)

let test_attributes () =
  let on_br what expected attributes =
    check tokens what [ Start ("br", expected) ] (read (Html.br attributes))
  in
  let defaults = Html.[ a_type "text"; a_class "field" ] in
  on_br "the last one counts" [ ("class", "field"); ("type", "email") ]
    (defaults @ [ Html.a_type "email" ]);
  on_br "in any case" [ ("title", "b") ] Html.[ a_title "a"; attribute "TITLE" "b" ];
  on_br "classes add up" [ ("class", "seat taken mine") ]
    Html.[ a_class "seat"; a_class "taken"; a_class "mine" ];
  let seat ~taken = Html.[ a_class "seat"; a_when taken (a_class "taken"); a_when taken a_disabled ] in
  on_br "a condition that holds" [ ("class", "seat taken"); ("disabled", "") ] (seat ~taken:true);
  on_br "and one that does not" [ ("class", "seat") ] (seat ~taken:false);
  on_br "nothing" [] [ Html.a_none ];
  on_br "data" [ ("data-seat-id", "<\"1\">") ] [ Html.a_data "seat-id" "<\"1\">" ];
  on_br "an event" [ ("onclick", "f(\"1 < 2\")") ] [ Html.a_on "click" "f(\"1 < 2\")" ];
  on_br "names of other libraries" [ (":class", "a"); ("x-on:click.once", "b"); ("viewbox", "0 0 1 1") ]
    Html.[ attribute ":class" "a"; attribute "x-on:click.once" "b"; attribute "viewBox" "0 0 1 1" ]

(* An address of a page inside of [srcdoc] is read twice, once as a value and once as HTML. *)
let test_srcdoc () =
  let page = Html.(p [ a_title "a \"b\" & c" ] [ text "<script>" ]) in
  match read (Html.iframe [ Html.a_srcdoc page ]) with
  | [ Start ("iframe", [ ("srcdoc", inside) ]); End "iframe" ] ->
    check tokens "the page"
      [ Start ("p", [ ("title", "a \"b\" & c") ]); Text "<script>"; End "p" ]
      (Markup.read inside)
  | found -> failf "found %a" (pp tokens) found

let test_refused_names () =
  List.iter
    (fun name -> refused (Printf.sprintf "%S" name) (fun () -> Html.attribute name "x"))
    [ ""; "a b"; "a\tb"; "a\nb"; "a\000"; "a\127"; "a>"; "a/b"; "a=b"; "a\"b"; "a'b"; "a<b";
      "onclick"; "ONCLICK"; "OnFocus"; "srcdoc"; "SrcDoc" ];
  List.iter
    (fun name ->
      let what = Printf.sprintf "data-%S" name in
      refused what (fun () -> Html.a_data name "x"))
    [ ""; "seatId"; "a b"; "a>"; "a=" ];
  List.iter
    (fun name -> refused (Printf.sprintf "aria-%S" name) (fun () -> Html.a_aria name "x"))
    [ ""; "a b"; "a>" ];
  List.iter
    (fun event -> refused (Printf.sprintf "on%S" event) (fun () -> Html.a_on event "x"))
    [ ""; "Click"; "a b"; "a=" ]

(* {1 Addresses} *)

let blocked = "about:blank#blocked"

let test_addresses () =
  let value attribute =
    match read (Html.br [ attribute ]) with
    | [ Start ("br", [ (_, value) ]) ] -> value
    | found -> failf "found %a" (pp tokens) found
  in
  let program = "\tJava\nscript:alert(1)" and address = "/seats?from=javascript:" in
  List.iter
    (fun (name, attribute) ->
      check string name blocked (value (attribute program));
      check string name address (value (attribute address)))
    (Html.
       [ "a_href", a_href; "a_src", a_src; "a_action", a_action; "a_formaction", a_formaction ]
     @ List.map
         (fun name -> (name, Html.attribute name))
         [ "href"; "HREF"; "src"; "action"; "formaction"; "FormAction"; "data"; "xlink:href"; "XLink:Href" ]);
  check string "a text that is no address" "javascript:alert(1)"
    (value (Html.a_title "javascript:alert(1)"))

(* {1 Responses} *)

let test_responses () =
  let name = "<Ann & Bob>" in
  let html = Html.(html [ a_lang "en" ] [ body [] [ text name ] ]) in
  let header = Kirin.Response.header in
  let page = Kirin.page html in
  check int "a page" 200 (Kirin.Response.status_code page);
  check (option string) "type" (Some "text/html; charset=utf-8") (header "content-type" page);
  check (option string) "search engines may show it" None (header "x-robots-tag" page);
  check tokens "with a doctype"
    [ Doctype "html"; Text "\n"; Start ("html", [ ("lang", "en") ]); Start ("body", []); Text name;
      End "body"; End "html" ]
    (Markup.read (Kirin.Response.body_to_string page));
  let part = Kirin.fragment ~status:`Unprocessable_entity Html.(p [] [ text name ]) in
  check int "a part of a page" 422 (Kirin.Response.status_code part);
  check (option string) "type" (Some "text/html; charset=utf-8") (header "content-type" part);
  check (option string) "search engines leave it alone" (Some "noindex") (header "x-robots-tag" part);
  check string "without a doctype" "<p>&lt;Ann &amp; Bob&gt;</p>" (Kirin.Response.body_to_string part);
  check int "a page with an error" 404 (Kirin.Response.status_code (Kirin.page ~status:`Not_found html))

let () =
  run "Html"
    [ ( "any text",
        List.map QCheck_alcotest.to_alcotest [ prop_tokens; prop_noscript; prop_json_script ] );
      ( "content",
        [ test_case "texts" `Quick test_texts;
          test_case "the first line break" `Quick test_first_line_break;
          test_case "scripts and styles" `Quick test_scripts ] );
      ( "attributes",
        [ test_case "one of each name" `Quick test_attributes;
          test_case "a page in an attribute" `Quick test_srcdoc;
          test_case "names that are none" `Quick test_refused_names;
          test_case "addresses" `Quick test_addresses ] );
      ("responses", [ test_case "a page and a part of one" `Quick test_responses ]) ]
