type t = Html_tree.t
type attribute = Html_tree.attribute

let text s = Html_tree.Text s
let textf format = Printf.ksprintf text format
let raw html = Html_tree.Raw html
let concat parts = Html_tree.Group parts
let empty = concat []
let to_string = Html_tree.to_string

(* {1 Attributes} *)

let a_none : attribute = None
let a_when condition attribute = if condition then attribute else a_none

(* The names that these four get are right: they are in this file, or checked. *)
let value_of name value : attribute = Some (name, value)
let flag name = value_of name ""
let number name n = value_of name (string_of_int n)
let address_in name address = value_of name (Url.block_script address)

(* https://html.spec.whatwg.org/multipage/syntax.html#attributes-2 *)
let is_name_char = function
  | '\000' .. ' ' | '"' | '\'' | '>' | '/' | '=' | '<' | '\127' -> false
  | _ -> true

let check_name ~fn name =
  if name = "" || not (String.for_all is_name_char name) then
    invalid_arg (Printf.sprintf "Html.%s: no attribute can have the name %S" fn name)

let attribute name value =
  check_name ~fn:"attribute" name;
  match String.lowercase_ascii name with
  | "srcdoc" -> invalid_arg "Html.attribute: a page inside of srcdoc is for a_srcdoc"
  | "href" | "xlink:href" | "src" | "action" | "formaction" | "data" -> address_in name value
  | lowercase when String.starts_with ~prefix:"on" lowercase ->
    invalid_arg (Printf.sprintf "Html.attribute: the program of %s is for a_on" name)
  | _ -> value_of name value

let a_data name value =
  check_name ~fn:"a_data" name;
  if String.exists (function 'A' .. 'Z' -> true | _ -> false) name then
    invalid_arg (Printf.sprintf "Html.a_data: browsers do not see the capital letters in %s" name);
  value_of ("data-" ^ name) value

let a_aria name value =
  check_name ~fn:"a_aria" name;
  value_of ("aria-" ^ name) value

let a_role = value_of "role"
let a_srcdoc page = value_of "srcdoc" (to_string page)

let way_to_send name (way : [ `GET | `POST | `Dialog ]) =
  value_of name (match way with `GET -> "get" | `POST -> "post" | `Dialog -> "dialog")

let a_method = way_to_send "method"
let a_formmethod = way_to_send "formmethod"

let a_on event program =
  if event = "" || not (String.for_all (function 'a' .. 'z' -> true | _ -> false) event) then
    invalid_arg (Printf.sprintf "Html.a_on: %S is no event" event);
  value_of ("on" ^ event) program

let a_href = address_in "href"
let a_src = address_in "src"
let a_action = address_in "action"
let a_formaction = address_in "formaction"

let a_allowfullscreen = flag "allowfullscreen"
let a_alpha = flag "alpha"
let a_async = flag "async"
let a_autofocus = flag "autofocus"
let a_autoplay = flag "autoplay"
let a_checked = flag "checked"
let a_controls = flag "controls"
let a_customelementregistry = flag "customelementregistry"
let a_default = flag "default"
let a_defer = flag "defer"
let a_disabled = flag "disabled"
let a_formnovalidate = flag "formnovalidate"
let a_headingreset = flag "headingreset"
let a_hidden = flag "hidden"
let a_inert = flag "inert"
let a_ismap = flag "ismap"
let a_itemscope = flag "itemscope"
let a_loop = flag "loop"
let a_multiple = flag "multiple"
let a_muted = flag "muted"
let a_nomodule = flag "nomodule"
let a_novalidate = flag "novalidate"
let a_open = flag "open"
let a_playsinline = flag "playsinline"
let a_readonly = flag "readonly"
let a_required = flag "required"
let a_reversed = flag "reversed"
let a_selected = flag "selected"
let a_shadowrootclonable = flag "shadowrootclonable"
let a_shadowrootcustomelementregistry = flag "shadowrootcustomelementregistry"
let a_shadowrootdelegatesfocus = flag "shadowrootdelegatesfocus"
let a_shadowrootserializable = flag "shadowrootserializable"
let a_switch = flag "switch"

let a_cols = number "cols"
let a_colspan = number "colspan"
let a_headingoffset = number "headingoffset"
let a_height = number "height"
let a_maxlength = number "maxlength"
let a_minlength = number "minlength"
let a_rows = number "rows"
let a_rowspan = number "rowspan"
let a_size = number "size"
let a_span = number "span"
let a_start = number "start"
let a_tabindex = number "tabindex"
let a_width = number "width"

let a_abbr = value_of "abbr"
let a_accept = value_of "accept"
let a_accept_charset = value_of "accept-charset"
let a_accesskey = value_of "accesskey"
let a_allow = value_of "allow"
let a_alt = value_of "alt"
let a_as = value_of "as"
let a_autocapitalize = value_of "autocapitalize"
let a_autocomplete = value_of "autocomplete"
let a_autocorrect = value_of "autocorrect"
let a_blocking = value_of "blocking"
let a_charset = value_of "charset"
let a_cite = value_of "cite"
let a_class = value_of "class"
let a_closedby = value_of "closedby"
let a_color = value_of "color"
let a_colorspace = value_of "colorspace"
let a_command = value_of "command"
let a_commandfor = value_of "commandfor"
let a_content = value_of "content"
let a_contenteditable = value_of "contenteditable"
let a_coords = value_of "coords"
let a_crossorigin = value_of "crossorigin"
let a_datetime = value_of "datetime"
let a_decoding = value_of "decoding"
let a_dir = value_of "dir"
let a_dirname = value_of "dirname"
let a_download = value_of "download"
let a_draggable = value_of "draggable"
let a_enctype = value_of "enctype"
let a_enterkeyhint = value_of "enterkeyhint"
let a_fetchpriority = value_of "fetchpriority"
let a_for = value_of "for"
let a_form = value_of "form"
let a_formenctype = value_of "formenctype"
let a_formtarget = value_of "formtarget"
let a_headers = value_of "headers"
let a_high = value_of "high"
let a_hreflang = value_of "hreflang"
let a_http_equiv = value_of "http-equiv"
let a_id = value_of "id"
let a_imagesizes = value_of "imagesizes"
let a_imagesrcset = value_of "imagesrcset"
let a_inputmode = value_of "inputmode"
let a_integrity = value_of "integrity"
let a_is = value_of "is"
let a_itemid = value_of "itemid"
let a_itemprop = value_of "itemprop"
let a_itemref = value_of "itemref"
let a_itemtype = value_of "itemtype"
let a_kind = value_of "kind"
let a_label = value_of "label"
let a_lang = value_of "lang"
let a_list = value_of "list"
let a_loading = value_of "loading"
let a_low = value_of "low"
let a_max = value_of "max"
let a_media = value_of "media"
let a_min = value_of "min"
let a_name = value_of "name"
let a_nonce = value_of "nonce"
let a_optimum = value_of "optimum"
let a_pattern = value_of "pattern"
let a_ping = value_of "ping"
let a_placeholder = value_of "placeholder"
let a_popover = value_of "popover"
let a_popovertarget = value_of "popovertarget"
let a_popovertargetaction = value_of "popovertargetaction"
let a_poster = value_of "poster"
let a_preload = value_of "preload"
let a_referrerpolicy = value_of "referrerpolicy"
let a_rel = value_of "rel"
let a_sandbox = value_of "sandbox"
let a_scope = value_of "scope"
let a_shadowrootmode = value_of "shadowrootmode"
let a_shadowrootslotassignment = value_of "shadowrootslotassignment"
let a_shape = value_of "shape"
let a_sizes = value_of "sizes"
let a_slot = value_of "slot"
let a_spellcheck = value_of "spellcheck"
let a_srclang = value_of "srclang"
let a_srcset = value_of "srcset"
let a_step = value_of "step"
let a_style = value_of "style"
let a_target = value_of "target"
let a_title = value_of "title"
let a_translate = value_of "translate"
let a_type = value_of "type"
let a_usemap = value_of "usemap"
let a_value = value_of "value"
let a_wrap = value_of "wrap"
let a_writingsuggestions = value_of "writingsuggestions"

(* {1 Elements} *)

let container name attributes content = Html_tree.Element { name; attributes; content }
let void name attributes = Html_tree.Void { name; attributes }

(* https://html.spec.whatwg.org/multipage/syntax.html#syntax-tag-name; the first character
   makes it a tag, and these are all that the names of HTML, SVG and custom elements have. *)
let is_element_name name =
  let is_letter = function 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false in
  let is_char c =
    is_letter c || match c with '0' .. '9' | '-' | '.' | '_' | '\128' .. '\255' -> true | _ -> false
  in
  name <> "" && is_letter name.[0] && String.for_all is_char name

(* Browsers do not read what is inside of these like the rest of a page. Some of them are
   not in the standard any more, and browsers still know them. *)
let has_own_rules = function
  | "area" | "base" | "br" | "col" | "embed" | "hr" | "img" | "input" | "link" | "meta" | "source"
  | "track" | "wbr"
  | "script" | "style" | "title" | "textarea" | "pre" | "iframe"
  | "listing" | "noembed" | "noframes" | "plaintext" | "xmp" -> true
  | _ -> false

let element name =
  if not (is_element_name name) then
    invalid_arg (Printf.sprintf "Html.element: no element can have the name %S" name);
  if has_own_rules (String.lowercase_ascii name) then
    invalid_arg
      (Printf.sprintf "Html.element: browsers have rules of their own for the content of %s" name);
  container name

(* Browsers drop a line break that comes directly after some start tags. With this one, they
   leave those of the text alone. *)
let extra_line_break = raw "\n"

let html = container "html"
let head = container "head"
let title attributes content = container "title" attributes [ text content ]
let base = void "base"
let link = void "link"
let meta = void "meta"
let body = container "body"

let article = container "article"
let section = container "section"
let nav = container "nav"
let aside = container "aside"
let h1 = container "h1"
let h2 = container "h2"
let h3 = container "h3"
let h4 = container "h4"
let h5 = container "h5"
let h6 = container "h6"
let hgroup = container "hgroup"
let header = container "header"
let footer = container "footer"
let address = container "address"

let p = container "p"
let hr = void "hr"
let pre attributes content = container "pre" attributes (extra_line_break :: content)
let blockquote = container "blockquote"
let ol = container "ol"
let ul = container "ul"
let menu = container "menu"
let li = container "li"
let dl = container "dl"
let dt = container "dt"
let dd = container "dd"
let figure = container "figure"
let figcaption = container "figcaption"
let main = container "main"
let search = container "search"
let div = container "div"

let a = container "a"
let em = container "em"
let strong = container "strong"
let small = container "small"
let s = container "s"
let cite = container "cite"
let q = container "q"
let dfn = container "dfn"
let abbr = container "abbr"
let ruby = container "ruby"
let rt = container "rt"
let rp = container "rp"
let data = container "data"
let time = container "time"
let code = container "code"
let var = container "var"
let samp = container "samp"
let kbd = container "kbd"
let sub = container "sub"
let sup = container "sup"
let i = container "i"
let b = container "b"
let u = container "u"
let mark = container "mark"
let bdi = container "bdi"
let bdo = container "bdo"
let span = container "span"
let br = void "br"
let wbr = void "wbr"
let ins = container "ins"
let del = container "del"

let picture = container "picture"
let source = void "source"
let img = void "img"
let iframe attributes = container "iframe" attributes []
let embed = void "embed"
let object_ = container "object"
let video = container "video"
let audio = container "audio"
let track = void "track"
let map = container "map"
let area = void "area"

let table = container "table"
let caption = container "caption"
let colgroup = container "colgroup"
let col = void "col"
let tbody = container "tbody"
let thead = container "thead"
let tfoot = container "tfoot"
let tr = container "tr"
let td = container "td"
let th = container "th"

let form = container "form"
let label = container "label"
let input = void "input"
let button = container "button"
let select = container "select"
let datalist = container "datalist"
let optgroup = container "optgroup"
let option = container "option"
let selectedcontent attributes = container "selectedcontent" attributes []
let textarea attributes content =
  container "textarea" attributes [ extra_line_break; text content ]
let output = container "output"
let progress = container "progress"
let meter = container "meter"
let fieldset = container "fieldset"
let legend = container "legend"

let details = container "details"
let summary = container "summary"
let dialog = container "dialog"

let noscript = container "noscript"
let template = container "template"
let slot = container "slot"
let canvas = container "canvas"

(* {1 Scripts and styles} *)

(* Is there one of [tags] in [text]? They are in small letters, and all begin with [<]. *)
let contains_any tags text =
  let is_at i tag =
    i + String.length tag <= String.length text
    && String.equal tag (String.lowercase_ascii (String.sub text i (String.length tag)))
  in
  let rec from i =
    match String.index_from_opt text i '<' with
    | None -> false
    | Some i -> List.exists (is_at i) tags || from (i + 1)
  in
  from 0

let as_it_is ~fn name ~without attributes content =
  if contains_any without content then
    invalid_arg
      (Printf.sprintf "Html.%s: there is %s in the text" fn (String.concat " or " without));
  container name attributes [ raw content ]

(* After [<!--], a [<script] in the program can make browsers look over the end tag.
   https://html.spec.whatwg.org/multipage/scripting.html#restrictions-for-contents-of-script-elements *)
let inline_script = as_it_is ~fn:"inline_script" "script" ~without:[ "</script"; "<!--" ]
let style = as_it_is ~fn:"style" "style" ~without:[ "</style" ]
let script attributes = container "script" attributes []

let json_script attributes value =
  container "script" (a_type "application/json" :: attributes) [ raw (Json.for_script value) ]
