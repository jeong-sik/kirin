(* Every name of the standard has a function, and each function writes its own name. The names
   are those of https://html.spec.whatwg.org/multipage/indices.html on 27 December 2026. *)

open Alcotest
module Html = Kirin.Html

let elements =
  Html.[
      "a", a; "abbr", abbr; "address", address; "article", article; "aside", aside;
      "audio", audio; "b", b; "bdi", bdi; "bdo", bdo; "blockquote", blockquote; "body", body;
      "button", button; "canvas", canvas; "caption", caption; "cite", cite; "code", code;
      "colgroup", colgroup; "data", data; "datalist", datalist; "dd", dd; "del", del;
      "details", details; "dfn", dfn; "dialog", dialog; "div", div; "dl", dl; "dt", dt;
      "em", em; "fieldset", fieldset; "figcaption", figcaption; "figure", figure;
      "footer", footer; "form", form; "h1", h1; "h2", h2; "h3", h3; "h4", h4; "h5", h5;
      "h6", h6; "head", head; "header", header; "hgroup", hgroup; "html", html; "i", i;
      "ins", ins; "kbd", kbd; "label", label; "legend", legend; "li", li; "main", main;
      "map", map; "mark", mark; "menu", menu; "meter", meter; "nav", nav;
      "noscript", noscript; "object", object_; "ol", ol; "optgroup", optgroup;
      "option", option; "output", output; "p", p; "picture", picture; "pre", pre;
      "progress", progress; "q", q; "rp", rp; "rt", rt; "ruby", ruby; "s", s; "samp", samp;
      "search", search; "section", section; "select", select; "slot", slot; "small", small;
      "span", span; "strong", strong; "sub", sub; "summary", summary; "sup", sup;
      "table", table; "tbody", tbody; "td", td; "template", template; "tfoot", tfoot;
      "th", th; "thead", thead; "time", time; "tr", tr; "u", u; "ul", ul; "var", var;
      "video", video ]

(* They have an end tag, and nothing in front of it. *)
let without_content =
  Html.[
      "iframe", iframe; "selectedcontent", selectedcontent ]

let without_end_tag =
  Html.[
      "area", area; "base", base; "br", br; "col", col; "embed", embed; "hr", hr; "img", img;
      "input", input; "link", link; "meta", meta; "source", source; "track", track;
      "wbr", wbr ]

let with_text_only =
  Html.[
      "textarea", textarea; "title", title ]

let flags =
  Html.[
      "allowfullscreen", a_allowfullscreen; "alpha", a_alpha; "async", a_async;
      "autofocus", a_autofocus; "autoplay", a_autoplay; "checked", a_checked;
      "controls", a_controls; "customelementregistry", a_customelementregistry;
      "default", a_default; "defer", a_defer; "disabled", a_disabled;
      "formnovalidate", a_formnovalidate; "headingreset", a_headingreset; "hidden", a_hidden;
      "inert", a_inert; "ismap", a_ismap; "itemscope", a_itemscope; "loop", a_loop;
      "multiple", a_multiple; "muted", a_muted; "nomodule", a_nomodule;
      "novalidate", a_novalidate; "open", a_open; "playsinline", a_playsinline;
      "readonly", a_readonly; "required", a_required; "reversed", a_reversed;
      "selected", a_selected; "shadowrootclonable", a_shadowrootclonable;
      "shadowrootcustomelementregistry", a_shadowrootcustomelementregistry;
      "shadowrootdelegatesfocus", a_shadowrootdelegatesfocus;
      "shadowrootserializable", a_shadowrootserializable; "switch", a_switch ]

let numbers =
  Html.[
      "cols", a_cols; "colspan", a_colspan; "headingoffset", a_headingoffset;
      "height", a_height; "maxlength", a_maxlength; "minlength", a_minlength; "rows", a_rows;
      "rowspan", a_rowspan; "size", a_size; "span", a_span; "start", a_start;
      "tabindex", a_tabindex; "width", a_width ]

let texts =
  Html.[
      "abbr", a_abbr; "accept", a_accept; "accept-charset", a_accept_charset;
      "accesskey", a_accesskey; "action", a_action; "allow", a_allow; "alt", a_alt;
      "as", a_as; "autocapitalize", a_autocapitalize; "autocomplete", a_autocomplete;
      "autocorrect", a_autocorrect; "blocking", a_blocking; "charset", a_charset;
      "cite", a_cite; "class", a_class; "closedby", a_closedby; "color", a_color;
      "colorspace", a_colorspace; "command", a_command; "commandfor", a_commandfor;
      "content", a_content; "contenteditable", a_contenteditable; "coords", a_coords;
      "crossorigin", a_crossorigin; "datetime", a_datetime; "decoding", a_decoding;
      "dir", a_dir; "dirname", a_dirname; "download", a_download; "draggable", a_draggable;
      "enctype", a_enctype; "enterkeyhint", a_enterkeyhint; "fetchpriority", a_fetchpriority;
      "for", a_for; "form", a_form; "formaction", a_formaction; "formenctype", a_formenctype;
      "formtarget", a_formtarget; "headers", a_headers; "high", a_high; "href", a_href;
      "hreflang", a_hreflang; "http-equiv", a_http_equiv; "id", a_id;
      "imagesizes", a_imagesizes; "imagesrcset", a_imagesrcset; "inputmode", a_inputmode;
      "integrity", a_integrity; "is", a_is; "itemid", a_itemid; "itemprop", a_itemprop;
      "itemref", a_itemref; "itemtype", a_itemtype; "kind", a_kind; "label", a_label;
      "lang", a_lang; "list", a_list; "loading", a_loading; "low", a_low; "max", a_max;
      "media", a_media; "min", a_min; "name", a_name; "nonce", a_nonce; "optimum", a_optimum;
      "pattern", a_pattern; "ping", a_ping; "placeholder", a_placeholder;
      "popover", a_popover; "popovertarget", a_popovertarget;
      "popovertargetaction", a_popovertargetaction; "poster", a_poster; "preload", a_preload;
      "referrerpolicy", a_referrerpolicy; "rel", a_rel; "sandbox", a_sandbox;
      "scope", a_scope; "shadowrootmode", a_shadowrootmode;
      "shadowrootslotassignment", a_shadowrootslotassignment; "shape", a_shape;
      "sizes", a_sizes; "slot", a_slot; "spellcheck", a_spellcheck; "src", a_src;
      "srclang", a_srclang; "srcset", a_srcset; "step", a_step; "style", a_style;
      "target", a_target; "title", a_title; "translate", a_translate; "type", a_type;
      "usemap", a_usemap; "value", a_value; "wrap", a_wrap;
      "writingsuggestions", a_writingsuggestions ]

let written what expected html = check string what expected (Html.to_string html)

let test_elements () =
  let attributes = Html.[ a_id "x" ] in
  List.iter
    (fun (name, element) ->
      (* See the test of the first line break. *)
      let first = if String.equal name "pre" then "\n" else "" in
      written name
        (Printf.sprintf "<%s id=\"x\">%sy</%s>" name first name)
        (element attributes [ Html.text "y" ]))
    elements;
  List.iter
    (fun (name, element) ->
      written name (Printf.sprintf "<%s id=\"x\"></%s>" name name) (element attributes))
    without_content;
  List.iter
    (fun (name, element) -> written name (Printf.sprintf "<%s id=\"x\">" name) (element attributes))
    without_end_tag;
  written "title" "<title id=\"x\">y</title>" (Html.title attributes "y");
  written "textarea" "<textarea id=\"x\">\ny</textarea>" (Html.textarea attributes "y");
  written "script" "<script id=\"x\"></script>" (Html.script attributes);
  written "style" "<style id=\"x\">y</style>" (Html.style attributes "y")

let test_attributes () =
  let on_br attribute = Html.br [ attribute ] in
  List.iter
    (fun (name, attribute) -> written name (Printf.sprintf "<br %s=\"\">" name) (on_br attribute))
    flags;
  List.iter
    (fun (name, attribute) ->
      written name (Printf.sprintf "<br %s=\"-7\">" name) (on_br (attribute (-7))))
    numbers;
  List.iter
    (fun (name, attribute) ->
      written name (Printf.sprintf "<br %s=\"v\">" name) (on_br (attribute "v")))
    (("role", Html.a_role) :: ("data-seat", Html.a_data "seat") :: ("aria-label", Html.a_aria "label")
     :: texts);
  List.iter
    (fun (value, way) ->
      written value (Printf.sprintf "<br method=\"%s\">" value) (on_br (Html.a_method way));
      written value (Printf.sprintf "<br formmethod=\"%s\">" value) (on_br (Html.a_formmethod way)))
    [ ("get", `GET); ("post", `POST); ("dialog", `Dialog) ]

let refused what make =
  match make () with
  | (_ : Html.t) -> failf "%s is accepted" what
  | exception Invalid_argument _ -> ()

(* [element] makes the same as the functions, and nothing that has rules of its own. *)
let test_element () =
  List.iter
    (fun (name, element) ->
      if not (String.equal name "pre") then
        written name (Html.to_string (element [] [])) (Html.element name [] []))
    elements;
  written "names of SVG and of custom elements"
    "<linearGradient></linearGradient><font-face></font-face><x-seat_1.a></x-seat_1.a><x-가></x-가>"
    (Html.concat
       (List.map (fun name -> Html.element name [] [])
          [ "linearGradient"; "font-face"; "x-seat_1.a"; "x-가" ]));
  let with_own_rules =
    List.map fst without_end_tag @ List.map fst with_text_only
    @ [ "script"; "style"; "pre"; "iframe"; "listing"; "noembed"; "noframes"; "plaintext"; "xmp" ]
  in
  List.iter
    (fun name ->
      refused name (fun () -> Html.element name [] []);
      refused name (fun () -> Html.element (String.capitalize_ascii name) [] []))
    with_own_rules;
  List.iter
    (fun name -> refused (Printf.sprintf "%S" name) (fun () -> Html.element name [] []))
    [ ""; "1a"; "-a"; "가"; "a b"; "a>"; "a/"; "a<b"; "a\n"; "a\000"; "a\"b"; "a=b"; "!--"; "/p" ]

let () =
  run "Html_names"
    [ ( "names",
        [ test_case "elements" `Quick test_elements;
          test_case "attributes" `Quick test_attributes;
          test_case "other elements" `Quick test_element ] ) ]
