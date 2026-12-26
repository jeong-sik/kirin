(** Where a request goes: [https://host:port/path?query].

    A URL that two programs may read in two ways is refused and not repaired. One of
    them can be the check that a program makes of a URL from outside, and the other
    one this client. *)

type scheme = [ `Http | `Https ]

type host =
  | Name of string  (** In lower case. *)
  | Address of Eio.Net.Ipaddr.v4v6

type t = private {
  scheme : scheme;
  host : host;
  port : int;  (** 80 or 443 when the URL does not name one. *)
  path : string;  (** It begins with ["/"], and is percent-encoded. *)
  query : string option;  (** What follows the first ["?"]. *)
}

type error =
  | Bad_scheme  (** It does not begin with [http://] or [https://]. *)
  | User_info
      (** There is a name or a password in front of the host. These belong in the
          header field [Authorization]. *)
  | Bad_host
      (** There is no host, or something that is neither a name nor an IP address: a
          name with letters that are not ASCII, which has to be written as
          [xn--...], or a number such as [127.1], which some programs take for an
          address. For [https] also a name with an underscore: no certificate can be for
          one. *)
  | Bad_port
  | Bad_character of { at : int }
      (** A space, a control character, a backslash in the path, or a ["%"] there
          without two hexadecimal digits. [at] counts bytes from 0. See {!encode}. *)
  | Dot_segment
      (** The path has a segment ["."] or [".."], encoded or not. A server takes
          ["/users/.."] for another resource than the program meant when it put an
          identifier from outside there. *)

(** For people. It has nothing of the URL in it, which may contain a secret. *)
val error_to_string : error -> string

(** [of_string text] reads a URL. What follows a ["#"] is left out: a server never
    gets it. Characters in the path and in the query that are not ASCII are
    percent-encoded (RFC 3987 §3.1). *)
val of_string : string -> (t, error) result

val to_string : t -> string

(** [encode text] is [text] as one part of a URL, whatever is in it:
    [encode "a b/c"] is ["a%20b%2Fc"]. Of [""] it is [""], and ["/users/" ^ encode id]
    leads to another resource then. *)
val encode : string -> string

(** [encode_fields fields] is a query string, or the body of an HTML form:
    [encode_fields [ "q", "a b"; "page", "2" ]] is ["q=a%20b&page=2"]. A server reads
    this like what a browser sends, but the bytes are others, for a signature of them: a
    browser writes a space as ["+"], and the end of a line always as ["%0D%0A"]. *)
val encode_fields : (string * string) list -> string

(** [add_query fields url] is [url] with [fields] at the end of its query. *)
val add_query : (string * string) list -> t -> t

(** [resolve base link] is where [link] leads from [base], for the links of a page
    and for the field [Location] (RFC 3986 §5.2). [link] may be a whole URL, or a
    part of one such as ["../b?c"]. *)
val resolve : t -> string -> (t, error) result

(** {1 On the connection} *)

(** [authority url] is the host, with the port when it is not the usual one. *)
val authority : t -> string

(** [target url] is the path with the query. *)
val target : t -> string

(** [same_origin a b] is [true] when the scheme, the host and the port are equal. *)
val same_origin : t -> t -> bool
