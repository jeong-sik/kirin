(** Translations, and the language of a request.

    A catalogue holds the texts of all languages. It is built when the
    program starts, and it does not change: a function that adds a text
    returns a new catalogue. The language of a request is an argument, so
    requests on all domains can read one catalogue at the same time.

    {[
      let catalogue =
        I18n.create ()
        |> I18n.add_translations "en" [ ("greeting", "Hello, {{name}}!") ]
        |> I18n.add_translations "ko" [ ("greeting", "안녕하세요, {{name}}님!") ]
        |> I18n.add_plural "en" ~key:"items" ~one:"{{count}} item" ~other:"{{count}} items"

      let handler req =
        let t = I18n.translator_for_header catalogue (Request.header "accept-language" req) in
        Response.text (t "greeting" ~args:[ ("name", "Mina") ] ())
    ]}

    Texts and arguments are plain text. For a page, put the result into a
    template with [{{name}}], or call {!Template.html_escape}.

    @since 1.0.0
    @status stable *)

(** {1 Types} *)

(** A language tag (RFC 5646) such as ["ko"], ["en-US"] or ["zh-Hant-TW"].
    Upper and lower case mean the same. Functions that build a catalogue
    raise [Invalid_argument] for any other text, for example ["ko_KR"], which
    no browser would ever ask for. *)
type locale = string

(** The name of a text, such as ["cart.title"]. *)
type key = string

(** A catalogue. *)
type t

(** {1 Plural Rules} *)

(** Plural category. *)
type plural_category = Zero | One | Few | Many | Other

(** [plural_category locale count] returns the plural category for a count
    in a given locale (simplified CLDR rules). *)
val plural_category : locale -> int -> plural_category

(** {1 Building a catalogue} *)

(** [create ?default_locale ()] is a catalogue without texts. The default
    locale (["en"]) answers when a request asks for no language that is
    there, and when a text is missing in the language of the request. *)
val create : ?default_locale:locale -> unit -> t

(** [add_translations locale pairs t] is [t] with these texts. A text with
    the same key is replaced. *)
val add_translations : locale -> (key * string) list -> t -> t

(** [add_plural locale ~key ~one ~other ?zero ?few ?many t] adds a plural
    translation. *)
val add_plural :
  locale ->
  key:key ->
  one:string ->
  other:string ->
  ?zero:string ->
  ?few:string ->
  ?many:string ->
  t -> t

(** [set_fallback ~locale ~fallback t] makes [fallback] answer for the texts
    that [locale] does not have, before the default locale does.

    @raise Invalid_argument if [locale] and [fallback] are the same, or if
    [fallback] already falls back to [locale], directly or through others. *)
val set_fallback : locale:locale -> fallback:locale -> t -> t

(** [available_locales t] are the locales that have been added, in
    alphabetical order. *)
val available_locales : t -> locale list

(** [has_locale locale t] is whether [locale] has been added. *)
val has_locale : locale -> t -> bool

(** {1 Loading from Files} *)

(** [load_json ~locale ~path t] loads translations from a JSON file.
    Returns [t] for chaining. *)
val load_json : locale:locale -> path:string -> t -> t

(** [load_directory ~path t] loads all JSON files from a directory
    (filename without .json extension is used as locale).
    Returns [t] for chaining. *)
val load_directory : path:string -> t -> t

(** {1 Translation} *)

(** [translate t ~locale ?args ?count key] is the text of [key] in [locale],
    or else in its fallbacks, or else in the default locale, or else [key]
    itself. [locale] can be any text: one that is not in the catalogue gets
    the default locale.

    Each [{{name}}] in the text is replaced by the value of [name] in [args],
    as in {!Template.interpolate}: values are not read again, and a name
    without a value stays as it is.

    [count] picks the plural form, by the rule of the language that the text
    was found in. It is also the value of [{{count}}], unless [args] has one,
    such as a formatted number. Without [count], a text with plural forms
    shows its form [other]. *)
val translate :
  t ->
  locale:locale ->
  ?args:(string * string) list ->
  ?count:int ->
  key ->
  string

(** {!translate} for one language. *)
type translator = key -> ?args:(string * string) list -> ?count:int -> unit -> string

val translator : t -> locale:locale -> translator

(** {1 The language of a request} *)

(** [parse_accept_language header] parses an Accept-Language header string.
    Returns a list of locales sorted by quality. *)
val parse_accept_language : string -> locale list

(** [detect_locale t accept_language] detects the best locale from
    an Accept-Language header value. *)
val detect_locale : t -> string -> locale

(** [translator_for_header t header] is the translator for the locale that
    {!detect_locale} finds, or for the default locale without a header. *)
val translator_for_header : t -> string option -> translator

(** {1 Formatting Utilities} *)

(** [format_number ?locale n] formats a number with locale-appropriate separators. *)
val format_number : ?locale:string -> float -> string

(** [format_currency ?locale ~currency amount] formats a currency value. *)
val format_currency : ?locale:string -> currency:string -> float -> string

(** [format_date ?locale ~year ~month ~day ()] formats a date according to locale. *)
val format_date : ?locale:string -> year:int -> month:int -> day:int -> unit -> string
