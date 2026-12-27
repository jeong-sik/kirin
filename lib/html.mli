(* with
   open Kirin.Html
   type seat = { id : string; name : string; free : bool; taken : bool } *)
(** HTML that functions put together.

    {[
      open Kirin.Html

      let row seat =
        li [ a_id ("seat-" ^ seat.id) ]
          [ a [ a_href (Kirin.Url.path [ "seats"; seat.id ]) ] [ text seat.name ];
            (if seat.free then empty else em [] [ text "taken" ]) ]

      let page seats =
        html [ a_lang "en" ]
          [ head [] [ title [] "Seats"; script [ a_src "/app.js"; a_defer ] ];
            body [] [ h1 [] [ text "Seats" ]; ul [] (List.map row seats) ] ]

      let show_seats _req = Kirin.page (page (load_seats ()))
    ]}

    HTML has a type of its own here, so nobody can take a text for it. What a user
    has typed comes in through {!text}, or as the value of an attribute, and both are
    escaped when the page is written: it cannot become an element or an attribute.
    {!raw} is the only way in for a string that is HTML already.

    Some strings are a piece of the program, and there nobody can escape what a user has
    typed: those for {!a_on}, {!a_style}, {!inline_script} and {!val-style}, and for [on] and
    [trigger] of [Kirin_htmx]. So are the names of attributes and elements, and the values
    that a library in the page runs, such as that of [x-data]. A search for [raw] and for
    these finds all places that need a second look.

    The module is meant to be opened at the top of a file with pages. The names of
    attributes begin with [a_], so that [id], [name] and [value] stay free for what
    a page shows. Which element may be inside of which is not checked.

    A value does not change. What is the same on every page can be made once, and be a part of
    all of them, in every domain.

    For a page that is a text with gaps in it, there is {!Template}.

    @since 3.0.0
    @status stable *)

type t

(** What the start tag of an element can have, such as [class="note"]. *)
type attribute

(** {1 Content} *)

(** [text s] shows [s], whatever is in it. HTML cannot have a NUL, so U+FFFD takes its
    place. *)
val text : string -> t

(** [textf "%d seats" n] is {!text} with a format like that of [Printf.sprintf]. *)
val textf : ('a, unit, string, t) format4 -> 'a

(** [raw html] is [html] as it is. It is for HTML that another program has made, such as
    {!Template.render} or one that reads Markdown. If a user can put something into [html]
    that nobody has escaped, it runs as a program on this site. *)
val raw : string -> t

(** Nothing. *)
val empty : t

(** One after the other, with no element around them. *)
val concat : t list -> t

(** [to_string t] is the HTML text of [t]. No spaces and no line breaks are added between
    elements. For a response there are {!Response.page} and {!Response.fragment}. *)
val to_string : t -> string

(** {1 Elements}

    All elements of the
    {{:https://html.spec.whatwg.org/multipage/indices.html#elements-3}HTML standard} have
    a function with their name, but for [object_], since [object] is a word of OCaml. Most
    take attributes and content:
    {[ p [ a_class "note" ] [ text "Doors open at "; strong [] [ text "seven" ] ] ]}
    Those that have no content, such as [br], take attributes only. [title] and
    [textarea] can contain nothing but text, so they take a string. *)

type element := attribute list -> t list -> t
type empty_element := attribute list -> t
type text_element := attribute list -> string -> t

(** {2 The document} *)

val html : element
val head : element
val title : text_element
val base : empty_element
val link : empty_element
val meta : empty_element
val body : element

(** {2 Sections} *)

val article : element
val section : element
val nav : element
val aside : element
val h1 : element
val h2 : element
val h3 : element
val h4 : element
val h5 : element
val h6 : element
val hgroup : element
val header : element
val footer : element
val address : element

(** {2 Blocks} *)

val p : element
val hr : empty_element

(** Line breaks and spaces count. One at the beginning stays, although browsers drop the first
    line break after the tag: there is always one more. *)
val pre : element

val blockquote : element
val ol : element
val ul : element
val menu : element
val li : element
val dl : element
val dt : element
val dd : element
val figure : element
val figcaption : element
val main : element
val search : element
val div : element

(** {2 Text} *)

val a : element
val em : element
val strong : element
val small : element
val s : element
val cite : element
val q : element
val dfn : element
val abbr : element
val ruby : element
val rt : element
val rp : element
val data : element
val time : element
val code : element
val var : element
val samp : element
val kbd : element
val sub : element
val sup : element
val i : element
val b : element
val u : element
val mark : element
val bdi : element
val bdo : element
val span : element
val br : empty_element
val wbr : empty_element
val ins : element
val del : element

(** {2 Pictures, sound and other pages} *)

val picture : element
val source : empty_element
val img : empty_element

(** Another page: {!a_src} or {!a_srcdoc}. *)
val iframe : empty_element

val embed : empty_element
val object_ : element
val video : element
val audio : element
val track : empty_element
val map : element
val area : empty_element

(** {2 Tables} *)

val table : element
val caption : element
val colgroup : element
val col : empty_element
val tbody : element
val thead : element
val tfoot : element
val tr : element
val td : element
val th : element

(** {2 Forms} *)

val form : element
val label : element
val input : empty_element
val button : element
val select : element
val datalist : element
val optgroup : element
val option : element
val selectedcontent : empty_element

(** Shows its text for changing it. A line break at the beginning stays, as in {!pre}. *)
val textarea : text_element

val output : element
val progress : element
val meter : element
val fieldset : element
val legend : element

(** {2 What opens and closes} *)

val details : element
val summary : element
val dialog : element

(** {2 For scripts} *)

val noscript : element
val template : element
val slot : element
val canvas : element

(** {2 Others} *)

(** [element name] is for elements that are not here: custom ones, and those of SVG and
    MathML.
    {[
      element "svg" [ attribute "viewBox" "0 0 10 10" ]
        [ element "circle" [ attribute "r" "5" ] [] ]
    ]}

    @raise Invalid_argument if [name] cannot be the name of an element, or if browsers
    read what is inside of it in another way than HTML, as with [script], [pre] and
    [br]. Those that the standard has are here, each with its own rules. *)
val element : string -> element

(** {1 Attributes}

    The attributes of the
    {{:https://html.spec.whatwg.org/multipage/indices.html#attributes-3}HTML standard} have
    functions with their names after [a_], and [_] in place of [-].

    A name is never what a user has typed: with htmx in the page, [data-hx-on-load] is a
    program.

    When an element gets two attributes with one name, the last one counts, as in
    [defaults @ given]. Classes add up:
    {[ li [ a_class "seat"; a_when seat.taken (a_class "taken") ] [ text seat.name ] ]} *)

(** [a_when condition attribute] is [attribute], or {!a_none} if [condition] does not
    hold. *)
val a_when : bool -> attribute -> attribute

(** No attribute. *)
val a_none : attribute

(** [attribute name value] is for attributes that are not here:
    {[ meta [ attribute "property" "og:title"; a_content seat.name ] ]}

    @raise Invalid_argument if [name] cannot be the name of an attribute, if it begins
    with [on] (that is {!a_on}), and if it is [srcdoc] ({!a_srcdoc}). *)
val attribute : string -> string -> attribute

(** [a_data "seat-id" id] is [data-seat-id], for scripts and style sheets of the page. A
    script reads it as [element.dataset.seatId].
    @raise Invalid_argument if the name has a capital letter, which a browser would read
    as a small one, or a character that no name can have. *)
val a_data : string -> string -> attribute

(** [a_aria "label" "Close"] is [aria-label]. *)
val a_aria : string -> string -> attribute

(** What an element is, for a screen reader, such as [alert] (WAI-ARIA). *)
val a_role : string -> attribute

(** {2 Addresses}

    When a browser goes to an address that begins with [javascript:], it runs the rest as
    a program on this site. So such an address becomes [about:blank#blocked], see
    {!Url.block_script}. These are the attributes that browsers open pages from. So are the
    [data] of an [object] and [xlink:href] in SVG, which {!val-attribute} makes by the same
    rule. Nothing checks the addresses that an [animate] or a [set] in SVG puts there
    later. *)

val a_href : string -> attribute
val a_src : string -> attribute
val a_action : string -> attribute
val a_formaction : string -> attribute

(** {2 With other values} *)

(** The page that an [iframe] shows. *)
val a_srcdoc : t -> attribute

(** How a form is sent. Browsers have no other ways, and read every other word as
    [get]. *)
val a_method : [ `GET | `POST | `Dialog ] -> attribute

(** The same for the button that sends the form. *)
val a_formmethod : [ `GET | `POST | `Dialog ] -> attribute

(** [a_on "click" program] is [onclick]: the browser runs [program] when somebody clicks on
    the element. [program] is JavaScript, so nothing that a user has typed may be in it. A
    value gets there through another attribute:
    {[ button [ a_data "id" seat.id; a_on "click" "choose(this.dataset.id)" ] [ text "Choose" ] ]}
    With a [Content-Security-Policy] that names the scripts of a page, it does not run.
    @raise Invalid_argument if the name of the event has anything but small letters. *)
val a_on : string -> string -> attribute

(** {2 Without a value}

    What counts is that they are there: [option [ a_when chosen a_selected ] ...]. *)

val a_allowfullscreen : attribute
val a_alpha : attribute
val a_async : attribute
val a_autofocus : attribute
val a_autoplay : attribute
val a_checked : attribute
val a_controls : attribute
val a_customelementregistry : attribute
val a_default : attribute
val a_defer : attribute
val a_disabled : attribute
val a_formnovalidate : attribute
val a_headingreset : attribute
val a_hidden : attribute
val a_inert : attribute
val a_ismap : attribute
val a_itemscope : attribute
val a_loop : attribute
val a_multiple : attribute
val a_muted : attribute
val a_nomodule : attribute
val a_novalidate : attribute
val a_open : attribute
val a_playsinline : attribute
val a_readonly : attribute
val a_required : attribute
val a_reversed : attribute
val a_selected : attribute
val a_shadowrootclonable : attribute
val a_shadowrootcustomelementregistry : attribute
val a_shadowrootdelegatesfocus : attribute
val a_shadowrootserializable : attribute
val a_switch : attribute

(** {2 Whole numbers} *)

val a_cols : int -> attribute
val a_colspan : int -> attribute
val a_headingoffset : int -> attribute
val a_height : int -> attribute
val a_maxlength : int -> attribute
val a_minlength : int -> attribute
val a_rows : int -> attribute
val a_rowspan : int -> attribute
val a_size : int -> attribute
val a_span : int -> attribute
val a_start : int -> attribute
val a_tabindex : int -> attribute
val a_width : int -> attribute

(** {2 Texts}

    The standard says which texts each of them can have. *)

val a_abbr : string -> attribute
val a_accept : string -> attribute
val a_accept_charset : string -> attribute
val a_accesskey : string -> attribute
val a_allow : string -> attribute
val a_alt : string -> attribute
val a_as : string -> attribute
val a_autocapitalize : string -> attribute
val a_autocomplete : string -> attribute
val a_autocorrect : string -> attribute
val a_blocking : string -> attribute
val a_charset : string -> attribute
val a_cite : string -> attribute
val a_class : string -> attribute
val a_closedby : string -> attribute
val a_color : string -> attribute
val a_colorspace : string -> attribute
val a_command : string -> attribute
val a_commandfor : string -> attribute
val a_content : string -> attribute
val a_contenteditable : string -> attribute
val a_coords : string -> attribute
val a_crossorigin : string -> attribute
val a_datetime : string -> attribute
val a_decoding : string -> attribute
val a_dir : string -> attribute
val a_dirname : string -> attribute
val a_download : string -> attribute
val a_draggable : string -> attribute
val a_enctype : string -> attribute
val a_enterkeyhint : string -> attribute
val a_fetchpriority : string -> attribute
val a_for : string -> attribute
val a_form : string -> attribute
val a_formenctype : string -> attribute
val a_formtarget : string -> attribute
val a_headers : string -> attribute
val a_high : string -> attribute
val a_hreflang : string -> attribute
val a_http_equiv : string -> attribute
val a_id : string -> attribute
val a_imagesizes : string -> attribute
val a_imagesrcset : string -> attribute
val a_inputmode : string -> attribute
val a_integrity : string -> attribute
val a_is : string -> attribute
val a_itemid : string -> attribute
val a_itemprop : string -> attribute
val a_itemref : string -> attribute
val a_itemtype : string -> attribute
val a_kind : string -> attribute
val a_label : string -> attribute
val a_lang : string -> attribute
val a_list : string -> attribute
val a_loading : string -> attribute
val a_low : string -> attribute
val a_max : string -> attribute
val a_media : string -> attribute
val a_min : string -> attribute
val a_name : string -> attribute
val a_nonce : string -> attribute
val a_optimum : string -> attribute
val a_pattern : string -> attribute
val a_ping : string -> attribute
val a_placeholder : string -> attribute
val a_popover : string -> attribute
val a_popovertarget : string -> attribute
val a_popovertargetaction : string -> attribute
val a_poster : string -> attribute
val a_preload : string -> attribute
val a_referrerpolicy : string -> attribute
val a_rel : string -> attribute
val a_sandbox : string -> attribute
val a_scope : string -> attribute
val a_shadowrootmode : string -> attribute
val a_shadowrootslotassignment : string -> attribute
val a_shape : string -> attribute
val a_sizes : string -> attribute
val a_slot : string -> attribute
val a_spellcheck : string -> attribute
val a_srclang : string -> attribute
val a_srcset : string -> attribute
val a_step : string -> attribute

(** CSS, which is a part of the program: what a user has typed could add more of it, and cover
    the page with the element. *)
val a_style : string -> attribute

val a_target : string -> attribute
val a_title : string -> attribute
val a_translate : string -> attribute
val a_type : string -> attribute
val a_usemap : string -> attribute
val a_value : string -> attribute
val a_wrap : string -> attribute
val a_writingsuggestions : string -> attribute

(** {1 Scripts and styles}

    What is inside of [<script>] and [<style>] is not HTML. Browsers take it as it is, up to
    the end tag, so nothing in it can be escaped. The texts that these functions take are
    parts of the program, and never contain a value: a script gets its values from
    {!json_script}, or from an attribute ({!a_data}).

    Only inside of an [svg] it is HTML for them. So these belong outside of a picture. *)

(** A script with an address: [script [ a_src "/app.js"; a_defer ]]. *)
val script : empty_element

(** [inline_script attributes program] has the program in the page. It is written as it is,
    so {!Security_headers.script_hash} of the same text is right for it.
    @raise Invalid_argument if [program] contains [</script] or [<!--], in any case: a
    browser would not read it to its end. Inside of a string in JavaScript, write
    [\x3C] for the [<]. *)
val inline_script : attribute list -> string -> t

(** [json_script attributes value] is a value for the scripts of the page:
    {[ json_script [ a_id "seats" ] (`List (List.map seat_to_json seats)) ]}
    A script reads it with
    [JSON.parse(document.getElementById("seats").textContent)]. Nothing in [value] can
    end the element, see {!Json.for_script}.

    The type is [application/json], unless [attributes] has another one, such as
    [a_type "application/ld+json"] for search engines.
    @raise Yojson.Json_error for a number that JSON does not have, such as [`Float nan]. *)
val json_script : attribute list -> Yojson.Safe.t -> t

(** [style attributes css]
    @raise Invalid_argument if [css] contains [</style], in any case. *)
val style : attribute list -> string -> t
