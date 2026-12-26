(** XML that functions put together: a map of the site for search engines, or a feed.

    {[
      let sitemap pages =
        let open Kirin.Xml in
        let page (address, day) =
          el "url" [] [ el "loc" [] [ text address ]; el "lastmod" [] [ text day ] ]
        in
        document "urlset" [ "xmlns", "http://www.sitemaps.org/schemas/sitemap/0.9" ]
          (List.map page pages)

      let show_sitemap _req =
        Kirin.data ~content_type:"application/xml" (sitemap (load_pages ()))
    ]}

    A reader of XML gives up at the first mistake, and then a feed is empty for
    everybody because of the title of one page. So whatever is in a text or in an
    attribute, the document can be read: what has a meaning in XML is escaped, and what
    XML cannot contain, such as a control character or bytes that are not UTF-8, becomes
    U+FFFD.

    @since 3.0.0
    @status stable *)

(** An element, or a text. *)
type t

val text : string -> t

(** [el name attributes content] is an element. No spaces and no line breaks are added to
    what is in it.
    @raise Invalid_argument if [name], or that of an attribute, does not consist of ASCII
    letters, digits and [_:-.] with one of the first two or a letter at the beginning, or
    if an attribute is there twice. *)
val el : string -> (string * string) list -> t list -> t

(** [document name attributes content] is the text of a document in UTF-8. Its root is
    [el name attributes content].
    @raise Invalid_argument as {!el} does. *)
val document : string -> (string * string) list -> t list -> string
