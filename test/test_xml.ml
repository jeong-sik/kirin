(* Documents in XML. *)

module Xml = Kirin.Xml

let declaration = "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
let check name wanted document = Alcotest.(check string) name (declaration ^ wanted ^ "\n") document

(* The example of docs/API.md. *)
let a_sitemap () =
  let open Xml in
  let page (address, day) =
    el "url" [] [ el "loc" [] [ text address ]; el "lastmod" [] [ text day ] ]
  in
  document "urlset" [ "xmlns", "http://www.sitemaps.org/schemas/sitemap/0.9" ]
    (List.map page
       [ "https://example.com/", "2026-12-27"; "https://example.com/a?b=c&d=e", "2026-12-26" ])
  |> check "every address"
       "<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">\
        <url><loc>https://example.com/</loc><lastmod>2026-12-27</lastmod></url>\
        <url><loc>https://example.com/a?b=c&amp;d=e</loc><lastmod>2026-12-26</lastmod></url>\
        </urlset>"

let texts_and_attributes () =
  let both s = Xml.document "a" [ "b", s ] [ Xml.text s ] in
  check "what has a meaning in XML" "<a b=\"&lt;b&gt; &amp;amp; &quot;'\">&lt;b&gt; &amp;amp; &quot;'</a>"
    (both "<b> &amp; \"'");
  check "not only ASCII" "<a b=\"농구 🏀\">농구 🏀</a>" (both "농구 🏀");
  (* A reader takes a line break in an attribute for a space. *)
  check "line breaks" "<a b=\"&#9;&#10;&#13;\">\t\n&#13;</a>" (both "\t\n\r");
  check "what XML cannot contain" "<a b=\"\u{FFFD}\u{FFFD}\u{FFFD}\">\u{FFFD}\u{FFFD}\u{FFFD}</a>"
    (both "\x00\x1b\u{FFFF}");
  check "bytes that are not UTF-8" "<a b=\"\u{FFFD}b\">\u{FFFD}b</a>" (both "\xffb");
  check "nothing in it" "<a b=\"\"/>" (Xml.document "a" [ "b", "" ] [])

let names () =
  let refused what fn =
    match fn () with
    | exception Invalid_argument _ -> ()
    | (_ : Xml.t) -> Alcotest.failf "accepted: %s" what
  in
  List.iter
    (fun name ->
      refused name (fun () -> Xml.el name [] []);
      refused name (fun () -> Xml.el "a" [ name, "" ] []))
    [ ""; "a b"; "1a"; "-a"; "a>"; "a/"; "a=\"\""; "가" ];
  refused "twice" (fun () -> Xml.el "a" [ "b", "1"; "c", "2"; "b", "3" ] []);
  check "with a prefix" "<atom:link xml:lang=\"ko\"/>" (Xml.document "atom:link" [ "xml:lang", "ko" ] [])

(* -- Reading it back -------------------------------------------------------- *)

type node =
  | Text of string
  | Element of string * (string * string) list * node list

let rec to_xml = function
  | Text s -> Xml.text s
  | Element (name, attributes, content) -> Xml.el name attributes (List.map to_xml content)

(* Reads what [Xml] writes, as a reader does by the rules of XML 1.0: it stops at a mistake. *)
module Reader = struct
  type t = { document : string; mutable at : int }

  let wrong t why = Alcotest.failf "%s at %d of %S" why t.at t.document
  let next t = if t.at < String.length t.document then t.document.[t.at] else wrong t "it ends"

  let skip t expected =
    let length = String.length expected in
    if t.at + length > String.length t.document || String.sub t.document t.at length <> expected then
      wrong t ("no " ^ expected);
    t.at <- t.at + length

  let rec up_to t is_end from =
    if is_end (next t) then String.sub t.document from (t.at - from)
    else begin
      t.at <- t.at + 1;
      up_to t is_end from
    end

  let reference t =
    skip t "&";
    let name = up_to t (Char.equal ';') t.at in
    skip t ";";
    match name with
    | "amp" -> "&"
    | "lt" -> "<"
    | "gt" -> ">"
    | "quot" -> "\""
    | "#9" -> "\t"
    | "#10" -> "\n"
    | "#13" -> "\r"
    | name -> wrong t ("unknown reference " ^ name)

  let is_quote c = c = '"'

  (* Until [ends], which stays. *)
  let rec characters t ends =
    match next t with
    | c when c = ends -> ""
    | '&' ->
      let one = reference t in
      one ^ characters t ends
    | '<' | '\r' -> wrong t "not allowed here"
    | _ ->
      let some = up_to t (fun c -> c = ends || c = '&' || c = '<' || c = '\r') t.at in
      let in_attributes = function '\t' | '\n' -> ' ' | c -> c in
      let some = if is_quote ends then String.map in_attributes some else some in
      some ^ characters t ends

  let name t = up_to t (function ' ' | '=' | '>' | '/' -> true | _ -> false) t.at

  let rec attributes t =
    match next t with
    | ' ' ->
      skip t " ";
      let name = name t in
      skip t "=\"";
      let value = characters t '"' in
      skip t "\"";
      (name, value) :: attributes t
    | _ -> []

  let rec element t =
    skip t "<";
    let name = name t in
    let attributes = attributes t in
    match next t with
    | '/' ->
      skip t "/>";
      Element (name, attributes, [])
    | _ ->
      skip t ">";
      let content = content t in
      skip t ("</" ^ name ^ ">");
      Element (name, attributes, content)

  and content t =
    match next t with
    | '<' when t.document.[t.at + 1] = '/' -> []
    | '<' ->
      let element = element t in
      element :: content t
    | _ ->
      let text = characters t '<' in
      Text text :: content t

  let read document =
    let t = { document; at = 0 } in
    skip t declaration;
    let root = element t in
    skip t "\n";
    if t.at <> String.length document then wrong t "there is more";
    root
end

(* Two texts in a row are one for a reader, and an empty one is none. *)
let rec as_read = function
  | Text s -> Text s
  | Element (name, attributes, content) ->
    let add node content =
      match as_read node, content with
      | Text "", content -> content
      | Text s, Text further :: content -> Text (s ^ further) :: content
      | node, content -> node :: content
    in
    Element (name, attributes, List.fold_right add content [])

let rec print = function
  | Text s -> Printf.sprintf "%S" s
  | Element (name, attributes, content) ->
    let attribute (name, value) = Printf.sprintf " %s=%S" name value in
    Printf.sprintf "%s%s[%s]" name
      (String.concat "" (List.map attribute attributes))
      (String.concat "; " (List.map print content))

let read_back =
  let open QCheck2 in
  let piece =
    Gen.oneof_list [ "a"; " "; "<"; ">"; "&"; "\""; "'"; "]]>"; "&amp;"; "<!--"; "\t"; "\n"; "\r"; "가"; "🏀" ]
  in
  let text = Gen.(map (String.concat "") (list_size (int_range 0 6) piece)) in
  let name = Gen.oneof_list [ "a"; "b"; "loc"; "atom:link"; "x-1.2_3" ] in
  let attributes =
    Gen.(map (fun (b, c) -> [ "b", b; "xml:lang", c ]) (pair text text) |> fun two -> oneof [ pure []; two ])
  in
  let element content = Gen.map3 (fun name attributes content -> Element (name, attributes, content)) name attributes content in
  let rec node depth =
    let words = Gen.map (fun s -> Text s) text in
    if depth = 0 then words else Gen.oneof [ words; root (depth - 1) ]
  and root depth = element (Gen.list_size (Gen.int_range 0 4) (node depth)) in
  Test.make ~name:"a reader finds what was put in" ~count:1000 ~print (root 3) (fun tree ->
    match tree with
    | Text _ -> true
    | Element (name, attributes, content) ->
      let document = Xml.document name attributes (List.map to_xml content) in
      let found = Reader.read document in
      if found <> as_read tree then Test.fail_reportf "%s, read from %S" (print found) document;
      true)

let () =
  let test name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "XML"
    [
      ( "documents",
        [ test "a sitemap" a_sitemap;
          test "texts and attributes" texts_and_attributes;
          test "names" names;
          QCheck_alcotest.to_alcotest read_back ] );
    ]
