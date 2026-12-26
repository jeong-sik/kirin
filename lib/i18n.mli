(** Translations, and the language of a request.

    A catalogue holds the texts of all languages. It is built when the
    program starts, and it does not change: a function that adds a text
    returns a new catalogue. The language of a request is an argument, so
    requests on all domains can read one catalogue at the same time.

    {[
      let catalogue =
        match I18n.load_directory ~path:"locales" (I18n.create ()) with
        | Ok catalogue -> catalogue
        | Error error -> failwith (I18n.load_error_to_string error)

      let handler req =
        let t = I18n.translator_for_header catalogue (Request.header "accept-language" req) in
        Response.text (t "greeting" ~args:[ ("name", "Mina") ] ())
        (* So that a cache does not give it to readers of other languages. *)
        |> Response.with_header "vary" "Accept-Language"
    ]}

    {!add_translations} and {!add_plural} do the same for texts in the
    program.

    Texts and arguments are plain text. For a page, put the result into a
    template with [{{name}}], or call {!Template.html_escape}.

    {2 Placeholders}

    A placeholder is two opening braces, a name without braces in it, and two
    closing braces: [{{name}}]. Spaces around the name do not matter.

    A [{{] that belongs to no placeholder is unclosed, as in [Hello {{name],
    [Hello {{name}] and [{{a {{b}}]. That is a mistake of the author, so the
    text is refused when it is added or loaded. All other braces are plain
    text: [{name}], [}}], and the outer ones of [{{{name}}}]. To show two
    opening braces, take them from an argument.

    A no-break space (U+00A0) between the braces is refused as well, and so are
    the other spaces that nobody can see are special. Word processors put them
    in, French ones for example. Elsewhere in a text they are welcome.

    @since 1.0.0
    @status stable *)

(** {1 Types} *)

(** A language tag (RFC 5646) such as ["ko"], ["en-US"] or ["zh-Hant-TW"]: a
    language of two or three letters, and what follows it. Upper and lower
    case mean the same. Functions that build a catalogue raise
    [Invalid_argument] for any other text, for example ["ko_KR"] or
    ["english"], which no browser would ever ask for. *)
type locale = string

(** The name of a text, such as ["cart.title"]. *)
type key = string

(** A catalogue. *)
type t

(** {1 Building a catalogue} *)

(** [create ?default_locale ()] is a catalogue without texts. The default
    locale (["en"]) answers when a request asks for no language that is
    there, and when a text is missing in the language of the request. *)
val create : ?default_locale:locale -> unit -> t

(** [add_translations locale pairs t] is [t] with these texts. A text with
    the same key is replaced, also by a later one in [pairs].

    @raise Invalid_argument if a text has a mistake in a placeholder. *)
val add_translations : locale -> (key * string) list -> t -> t

(** The plural forms that languages have, with the names of CLDR. *)
type plural_category = Zero | One | Two | Few | Many | Other

(** [plural_category locale count] is the form that the language of [locale]
    uses for [count] things, by the cardinal rules of CLDR 48. A negative
    count has the form of its absolute value.

    [None] means that kirin has no rule for the language. It has those of all
    217 languages in CLDR 48: af ak am an ar ars as asa ast az bal be bem bez
    bg bho blo bm bn bo br brx bs ca ce ceb cgg chr ckb cs csw cv cy da de doi
    dsb dv dz ee el en eo es et eu fa ff fi fil fo fr fur fy ga gd gl gsw gu
    guw gv ha haw he hi hnj hr hsb hu hy ia id ie ig ii io is it iu ja jbo jgo
    jmc jv ka kab kaj kcg kde kea kk kkj kl km kn ko kok ks ksb ksh ku kw ky
    lag lb lg lij lkt lld ln lo lt lv mas mg mgo mk ml mn mr ms mt my nah naq
    nb nd ne nl nn nnh no nqo nr nso ny nyn om or os osa pa pap pcm pl prg ps
    pt rm ro rof ru rwk sah saq sat sc scn sd sdh se seh ses sg sgs shi si sk
    sl sma smi smj smn sms sn so sq sr ss ssy st su sv sw syr ta te teo th ti
    tig tk tn to tpi tr ts tzm ug uk ur uz ve vec vi vo vun wa wae wo xh xog
    yi yo yue zh zu.

    [count] is a whole number, so the forms that a language has for fractions
    only are never the answer: [Many] in cs, gv, lt, sgs and sk, and [Other]
    in be, pl, ru and uk. *)
val plural_category : locale -> int -> plural_category option

(** [add_plural locale ~key ?zero ?one ?two ?few ?many ~other t] is [t] with
    a text that depends on a number. Every language needs [other]. It also
    stands in for a form that is left out, so [~other] alone is enough for a
    language without plural forms, such as Korean. A form that the language
    does not use is never shown.

    @raise Invalid_argument if {!plural_category} has no rule for the
    language, or if a text has a mistake in a placeholder. *)
val add_plural :
  locale ->
  key:key ->
  ?zero:string ->
  ?one:string ->
  ?two:string ->
  ?few:string ->
  ?many:string ->
  other:string ->
  t -> t

(** [set_fallback ~locale ~fallback t] makes [fallback] answer for the texts
    that [locale] does not have, before the default locale does. [locale] is
    one of {!available_locales} then, even if it has no texts of its own.

    @raise Invalid_argument if [locale] and [fallback] are the same, or if
    [fallback] already falls back to [locale], directly or through others. *)
val set_fallback : locale:locale -> fallback:locale -> t -> t

(** [available_locales t] are the locales that have been added, in
    alphabetical order. *)
val available_locales : t -> locale list

(** [has_locale locale t] is whether [locale] has been added. *)
val has_locale : locale -> t -> bool

(** {1 Loading from files}

    A file has the texts of one language, as a JSON object:

    {v
    {
      "title": "Shop",
      "nav": { "home": "Home", "cart": "Cart" },
      "items": { "one": "{{count}} item", "other": "{{count}} items" }
    }
    v}

    This file has the keys [title], [nav.home], [nav.cart] and [items]. An
    object that uses no other names than [zero], [one], [two], [few], [many]
    and [other] holds the plural forms of one text. Every other object is a
    group, and its name and a dot come before the keys in it. A key can also
    be written with its dots, as ["nav.home"].

    Texts replace those that the catalogue has for the same locale and key.
    A mistake in a file is an error, so nothing in it is left out unseen.
    Only a misspelt [other] cannot be told from a name in a group:
    [{"one": "an item", "othr": "items"}] has the keys [items.one] and
    [items.othr]. *)

(** Why a file was refused. If the mistake is in one plural form, the key is
    that of the form: [items.one]. *)
type problem =
  | Unreadable of string  (** What the file system says. *)
  | Not_a_language_tag of string  (** The locale; see {!locale}. *)
  | Not_json of string  (** What the JSON parser says. *)
  | Not_an_object
  | Not_a_text of key  (** The value is a number, a list, null, ... *)
  | Unclosed_placeholder of key  (** As in [Hello {{name}]. *)
  | Invisible_character of { key : key; character : Uchar.t }
      (** A no-break space, for example, between the braces of a placeholder. *)
  | Duplicate_key of key
  | Plural_without_other of key
  | Not_a_plural_form of key
      (** A name next to [other] and another plural form, but not the name of
          one: [items.=0] for [{"one": ..., "other": ..., "=0": ...}]. *)
  | No_plural_rule of key
      (** Plural forms in a language that {!plural_category} does not know. *)
  | No_translation_file  (** The directory has nothing that ends in [.json]. *)

(** The first mistake in the file or directory [path]. *)
type load_error = { path : string; problem : problem }

(** [load_error_to_string error] is a text such as
    [locales/ko.json: "items" has plural forms, but not "other"]. *)
val load_error_to_string : load_error -> string

(** [load_json ~locale ~path t] is [t] with the texts of the file [path].
    Reads through {!Fs_compat}. *)
val load_json : locale:locale -> path:string -> t -> (t, load_error) result

(** [load_directory ~path t] loads the files of the directory that end in
    [.json]. Their names are locales: [ko.json], [pt-BR.json]. There has to be
    at least one. Everything else in the directory is ignored. *)
val load_directory : path:string -> t -> (t, load_error) result

(** {1 Translation} *)

(** [translate t ~locale ?args ?count key] is the text of [key] in [locale],
    or else in its fallbacks, or else in the default locale, or else [key]
    itself. [locale] can be any text: one that is not in the catalogue gets
    the default locale, so [ko-KR] does not get the texts of [ko]. A tag from
    elsewhere, such as the settings of a user, has to go through
    {!detect_locale}: [detect_locale t "ko-KR"] is [ko].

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

(** [detect_locale t header] is the locale of [t] for an [Accept-Language]
    header (RFC 9110, section 12.5.4), or the default locale. A response that
    depends on it needs [Vary: Accept-Language], or a cache may give it to
    readers of other languages.

    The languages in the header are tried by their weight, and the first one
    with an answer decides. Each is shortened from the end until there is a
    locale with this name (the lookup of RFC 4647, section 3.4): [ko-KR] finds
    [ko], and [en-US] does not find [en-GB]. So name a locale after the
    language alone, unless there are several variants of it.

    If there is no such locale, a language without a region stands for all its
    variants: [pt] finds [pt-BR], but [pt-PT] does not. If there are several,
    the answer is the one that the header prefers, or else the default locale
    if it is one of them, or else the first in alphabetical order.

    Some languages are written in several scripts. Their names are compared
    with the script that is usual in the region, by the likelySubtags of CLDR
    48: [zh-TW] means [zh-Hant-TW], in Traditional Chinese, and [zh] means
    [zh-Hans]. So [zh-TW] finds [zh-TW], [zh-Hant-TW] or [zh-Hant], then
    another region with the same script, such as [zh-HK]. A locale in another
    script is the answer only if there is none in the right one: then [zh-TW]
    finds [zh], but never [zh-CN].

    A header can have such a language alone and also with a region or a script.
    Then the preferred one of these tells the script of the language alone: in
    [zh, zh-HK;q=0.9], [zh] means [zh-Hant].

    A locale is refused if the weight of the longest matching name in the
    header is 0. The default locale is the answer when nothing else is left,
    even if it is refused. [*] and malformed parts of the header are ignored. *)
val detect_locale : t -> string -> locale

(** [parse_accept_language header] are the languages in the header, the
    preferred ones first, without those that have the weight 0, [*] and
    malformed parts. *)
val parse_accept_language : string -> locale list

(** [translator_for_header t header] is the translator for the locale that
    {!detect_locale} finds, or for the default locale without a header. The
    response needs [Vary: Accept-Language] in both cases. *)
val translator_for_header : t -> string option -> translator

(** {1 Numbers, money and dates}

    kirin has the formats of CLDR 48 for the languages [ar], [cs], [de], [en],
    [es], [fr], [it], [ja], [ko], [nl], [pl], [pt], [ru], [sk], [th], [uk],
    [vi] and [zh]. They hold for the language alone and for its main region:
    [en-US], [es-ES], [pt-BR], [zh-CN], [zh-Hans] and so on ([ar] only alone).

    Every other locale gets a form that all readers understand: [1234567.5],
    [12.50 EUR], [2024-01-05]. So do the other regions of these languages.
    They write the same text with another meaning: [05/01/2024] is in May in
    the United States and in January in the United Kingdom.

    For the same reason, dates in [en] differ from CLDR on purpose. CLDR puts
    the month first, but [en] is also what {!detect_locale} finds for British
    readers of a site with one English translation. So [en] writes
    [2024-01-05], and only [en-US] writes [01/05/2024].

    Spaces in a number, and between a number and its currency, are no-break
    spaces: U+00A0, or U+202F in French numbers. *)

(** [format_number ?locale n] is [n] with all its digits, [1,234,567.89] in
    English. The default for [locale] is ["en"], here and below. NaN and the
    infinities are [NaN], [∞] and [-∞]. *)
val format_number : ?locale:locale -> float -> string

(** [format_currency ?locale ~currency amount] is an amount of money,
    [$1,234.50] in English. [currency] is an ISO 4217 code, in any case.

    The amount is rounded to the digits that the currency has after the point
    in CLDR 48: none for 46 currencies such as [JPY], [KRW] and [HUF], three
    for [BHD], [JOD], [KWD], [LYD], [OMR] and [TND], four for [CLF] and [UYW],
    and two for all others. A five rounds away from zero.

    [USD], [EUR], [GBP], [CNY], [JPY] and [KRW] have a symbol. Any other
    currency is shown by its code: [PLN 12.50]. *)
val format_currency : ?locale:locale -> currency:string -> float -> string

(** [format_date ?locale ~year ~month ~day ()] is the date in digits:
    [25.12.2024] in German, [2024년 12월 25일] in Korean, [2024-12-25] in
    English and [12/25/2024] in [en-US]. [year] is in the Common Era; Thai adds
    543 for the Buddhist Era. The three numbers are not checked. *)
val format_date : ?locale:locale -> year:int -> month:int -> day:int -> unit -> string
