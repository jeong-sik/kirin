(** The field that names a download (RFC 6266). Internal to the library. *)

(** [attachment name] is the value of a Content-Disposition field that makes a
    browser save the content as [name]. A name that is more than plain ASCII is
    there twice: percent-encoded for the browsers of today (RFC 8187), and with
    [_] in place of what the others would misread. Slashes, backslashes and control
    characters become [_] in both, and bytes that are not UTF-8 become U+FFFD. *)
val attachment : string -> string
