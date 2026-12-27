(** Addresses of this site, put together from parts that may contain anything.

    {[
      Url.path [ "seats"; id ]
      Url.path ~query:[ ("q", text); ("page", "2") ] [ "search" ]
    ]}

    For the id ["a/b"] the first one is ["/seats/a%2Fb"], and the route
    [/seats/:id] reads ["a/b"] from it. With [^] it would be the address of
    another route.

    @since 3.0.0
    @status stable *)

(** [path parts] is a slash, and [parts] with slashes between them. What a part
    contains stays a part of it: a slash is written as [%2F], and a letter of any
    language is percent-encoded UTF-8. [path []] is ["/"], and
    [path [ "seats"; "" ]] is ["/seats/"].

    [query] is what follows the question mark, see {!Urlencoded.encode}. An empty
    list is no question mark. [fragment] is the id of the element that the browser
    shows first.

    Three parts cannot be written. Browsers take ["."] and [".."] out of an
    address, percent-encoded ones too. With an empty first part, the address would
    begin with two slashes, and lead to another site. U+FFFD takes their place, the
    character for what cannot be shown: such an address leads to a page that does
    not exist, and not to one that nobody meant. The same holds for a NUL and for
    bytes that are not UTF-8. A name that people choose freely belongs into [query],
    where every text can be written. *)
val path : ?query:(string * string) list -> ?fragment:string -> string list -> string

(** [ascii address] is a whole address as a header field needs it: what no address can
    contain, such as a space or [가], is percent-encoded. A [%] stays as it is, so nothing
    is encoded twice. {!Response.redirect} does this with every address. *)
val ascii : string -> string

(** [block_script address] is [address], unless its scheme is [javascript]. A
    browser that goes to ["javascript:..."] runs the rest as a program, with the
    rights of the page that it is on. Then it is ["about:blank#blocked"], which is an
    empty page. The scheme is read as browsers do it: in any case, with line breaks and
    tabs anywhere in it, and with spaces in front.

    {!Html} does this for the attributes that browsers open pages from, see
    {!Html.a_href}. An address that reaches the browser in another way needs it from you,
    such as one inside of JSON, or the values of an [animate] in SVG. *)
val block_script : string -> string
