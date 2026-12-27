(** The target of a request: what stands between the method and the version on
    the request line.

    A proxy in front of the server, a middleware that checks access, the router
    and the handler have to agree on which resource a target names. So it is
    read once, here, and a target that two programs may read differently is
    refused instead of repaired. *)

type t = private {
  path : string;
      (** As the client sent it: it starts with ["/"] and is still
          percent-encoded, so ["/a%2Fb"] and ["/a/b"] are two paths. *)
  segments : string list;
      (** What stands between the slashes of [path], percent-decoded, valid
          UTF-8 and without NUL. No segment is ["."] or [".."].
          ["/"] has none, ["/a/b"] has [["a"; "b"]], ["/a/"] has [["a"; ""]]
          and ["//a"] has [[""; "a"]]. *)
  query : string option;
      (** What follows the first ["?"], as the client sent it. *)
}

type error =
  | Unknown_form
      (** Neither ["/path"] nor ["http://host/path"] (RFC 9112 §3.2). *)
  | Bad_character of char
      (** A control character, a space, ["#"], or ["\\"] in the path. *)
  | Bad_escape
      (** The path has a ["%"] without two hexadecimal digits, an encoded NUL,
          or text that is not UTF-8. *)
  | Dot_segment
      (** ["."] or [".."], encoded or not. Clients resolve these before they
          send a request (RFC 3986 §5.2.4). *)

val pp_error : Format.formatter -> error -> unit

(** [parse s] reads the target [s] of any method but CONNECT. The first
    component is the authority of a target in absolute form,
    ["http://host:port/path"], which every server has to accept
    (RFC 9112 §3.2.2). *)
val parse : string -> (string option * t, error) result

(** [is_authority s] is [true] when [s] is a host with an optional port, as in
    a Host header field: a registered name, an IPv4 address, or an IPv6 address
    in brackets. A user name in front of it is refused (RFC 9110 §4.2.4), and
    so is an empty host. *)
val is_authority : string -> bool
