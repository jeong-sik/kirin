(** The [Origin] header: which page made a browser send a request (RFC 6454).

    @since 3.0.0
    @status stable *)

type t

(** [parse text] is the origin that [text] stands for: a scheme, ["://"] and a
    host, with the port if it is not the usual one, such as
    ["https://example.com"] and ["http://localhost:8000"]; or ["null"], which a
    page without an origin of its own sends, one in a sandboxed frame for
    example. [None] for anything else, such as the address of a page, or
    ["https://*.example.com"]: there are no wildcards.

    Upper and lower case mean the same, and so do ["https://example.com:443"]
    and ["https://example.com"]. *)
val parse : string -> t option

(** What ["null"] stands for. A page of anybody can have it. *)
val null : t

(** [named ~by text] is the origin [text] that a program gives to the function [by].
    @raise Invalid_argument if it is none, or ["null"]. *)
val named : by:string -> string -> t

val equal : t -> t -> bool

(** [without_usual_port scheme host] is [host] without the port that a browser leaves
    out: [":80"] for ["http:"], and [":443"] for ["https:"]. *)
val without_usual_port : string -> string -> string

(** [is_loopback origin] is [true] for a page that comes from the machine of the
    browser: from ["localhost"], ["127.0.0.1"] or ["[::1]"], with any port. *)
val is_loopback : t -> bool

(** [names_host origin host] is [true] when [origin] has the host, and the port, of
    [host], such as the one in {!Request.host}. The scheme is not compared: behind a
    proxy that ends TLS, the server does not know its own. *)
val names_host : t -> string -> bool
