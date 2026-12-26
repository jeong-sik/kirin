(** The usual script of languages that are written in several, from the
    likelySubtags of CLDR 48. Internal to the library: [Language_tag] tells
    Traditional from Simplified Chinese with it. *)

(** [find ~language ~region] is the script in which people in [region] write
    [language], or for [None] most people anywhere: ["zh"] is ["hans"], and
    ["hant"] in ["tw"]. All codes are in lower case.

    The answer is [None] for all languages but 32: those whose script depends
    on the region, and [bs], [ff], [hi], [kok], [ks], [kxv], [shi] and [vai],
    for which CLDR has texts in a second script. [test/intl_tables.ml] has the
    reference for every language and region. *)
val find : language:string -> region:string option -> string option
