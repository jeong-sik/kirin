(** HTML templates with a Mustache-like syntax.

    A template is parsed once, when the program starts, and rendered for
    every request. A mistake in the text is an error of {!parse}, so no
    visitor sees it.

    {[
      let page = Template.parse_exn {|
        <h1>{{title}}</h1>
        <ul>
          {{#each items}}<li>{{name}}</li>{{else}}<li>nothing yet</li>{{/each}}
        </ul>
      |}

      let handler _req =
        let context = Template.context_of [
          ("title", `String "Fruit");
          ("items", `List [ `Assoc [ ("name", `String "Fig") ] ]);
        ] in
        Template.html context page
    ]}

    {2 Tags}

    {v
    {{name}}      the value, HTML-escaped
    {{{name}}}    the value as it is
    {{> name}}    another template, see "partials" below
    {{! text }}   nothing: a comment
    {{!-- text with {{tags}} --}}   nothing, up to the first --}}

    {{#if name}} ... {{else}} ... {{/if name}}
    {{#unless name}} ... {{else}} ... {{/unless name}}
    {{#each name}} ... {{else}} ... {{/each name}}
    v}

    [{{else}}] can be left out, and so can the name in an end tag
    ([{{/if}}]). Both belong to the innermost open section. The [{{else}}]
    part of [each] is for a list without items. Spaces and line breaks inside
    the braces do not matter; outside of them they are kept. Values are never
    searched for tags, so a page that has to show two opening braces can take
    them from a value.

    {2 Names}

    A name has letters, digits, [_], [-], [$], [:], [?] and non-ASCII
    characters other than spaces. Inside [each] it is looked up in the current
    item, then in the items around it, then in the context. In [user.name],
    [user] is looked up like that and [name] only in the user that was found.

    [this] is the current item, or the whole context outside of [each].
    [this.name] does not look further out, so it is the way to write a field
    that an item may lack: on a page with a [description], [{{description}}]
    prints that one for an item without its own. For the same reason, a
    partial that includes itself for the children of an item needs
    [{{#each this.children}}].

    [@index] (from 0), [@first] and [@last] are the place of the item in the
    innermost [each].

    A name that is found nowhere prints nothing and counts as false. The
    other false values are [null], [false], [0], the empty string and the
    empty list. Numbers print as in JSON but without an exponent, a list as
    [[array]] and an object as [[object]]. NaN and the infinities, which JSON
    does not have, print as [nan], [inf] and [-inf].

    @since 1.0.0
    @status stable *)

(** {1 Parsing} *)

(** A parsed template. It does not change, so all domains can render it. *)
type t

(** Why a template was refused. The strings are the text of the tag, such as
    [if user]. *)
type reason =
  | Unterminated_tag
      (** Two opening braces, but another brace or the end of the text comes
          before the closing ones. *)
  | Unterminated_comment  (** [{{!--] without [--}}]. *)
  | Tag_in_comment  (** Two opening braces in a comment without [--]. *)
  | Invisible_character of Uchar.t
      (** The no-break space U+00A0, or another space of Unicode, inside of a
          tag. A name with it looks like the same name without it. *)
  | Unknown_tag of string
  | Section_without_end of string  (** At the position of the opening tag. *)
  | End_without_section of string
  | Wrong_end of { expected : string; found : string }
      (** The innermost open section needs the end tag [expected]. *)
  | Else_without_section
  | Second_else of string  (** In the section that is named. *)

(** Where the tag starts. Both numbers count from 1; the column counts
    characters, not bytes. *)
type error = { line : int; column : int; reason : reason }

val error_to_string : error -> string

(** [parse text] is the template, or the first mistake in [text]. A byte
    order mark (U+FEFF) at the start of [text] is not a part of it. *)
val parse : string -> (t, error) result

(** [parse_exn text] is {!parse} for a template that is written in the
    program: called at the top level of a module, it stops a program with a
    broken template when it starts.
    @raise Invalid_argument with the text of {!error_to_string}. *)
val parse_exn : string -> t

(** {1 Context} *)

(** The values of a page: a JSON object, or any other JSON value for a
    template that only uses [this]. *)
type context = Yojson.Safe.t

val empty_context : context

(** [context pairs] is an object of strings. *)
val context : (string * string) list -> context

(** [context_of pairs] is an object. *)
val context_of : (string * Yojson.Safe.t) list -> context

(** {1 Rendering} *)

(** [partials name] is the template that [{{> name}}] includes. It is called
    at every include, so it should return templates that are parsed already.
    [None] prints nothing. A partial sees the names of the place where it is
    included. *)
type partials = string -> t option

(** No partials: every include prints nothing. *)
val no_partials : partials

(** Total partial expansions allowed in one render call (100_000). *)
val max_partial_expansions : int

(** [render ?partials context t] is the text of the page.

    Partials nest at most 32 deep and expand at most
    {!max_partial_expansions} times per call, so a cycle of partials ends.
    An include past either limit prints nothing, the rest still renders, and
    one [Logger.warn] line is written per limit and call. *)
val render : ?partials:partials -> context -> t -> string

(** [html ?partials context t] is a 200 response with the rendered page. *)
val html : ?partials:partials -> context -> t -> Response.t

(** {1 Text} *)

(** [html_escape text] replaces ampersands, angle brackets and both kinds of
    quotes, for HTML text and for attribute values in quotes. *)
val html_escape : string -> string

(** [interpolate text args] replaces [{{name}}] in plain text by the value of
    [name] in [args]. It reads [text] once and never looks into the values. A
    placeholder that [args] does not name stays as it is. Nothing is
    HTML-escaped. *)
val interpolate : string -> (string * string) list -> string
