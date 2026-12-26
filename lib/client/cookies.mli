(** The cookies of one visitor, kept and sent as a browser does it
    (draft-ietf-httpbis-rfc6265bis-22, §5.7 and §5.8).

    A request does not come from a page here, so [SameSite] has nothing to say, and there
    are no scripts for which [HttpOnly] would matter.

    Any domain may use a jar, and several fibers at a time. *)

type t

(** [create ()] is a jar without a cookie. *)
val create : unit -> t

(** [receive jar ~now url headers] keeps what the [Set-Cookie] fields of a response from
    [url] say. A cookie that a browser would not take is left out:
    - its [Domain] is not the host of [url] or a domain above it, or has no dot in it;
    - it is [Secure], and [url] is neither [https] nor on this machine;
    - it is not [Secure], and there is a [Secure] one that it would hide;
    - it is [SameSite=None] and not [Secure];
    - its name begins with [__Secure-] or [__Host-], and it does not keep that promise;
    - its name and its value have more than 4096 bytes together, or it has no name.

    A cookie lives for 400 days at most. A jar has room for 50 of each domain and for 3000
    in all; then the oldest one goes. Of a domain, one without [Secure] goes first: without
    TLS, anybody on the way can set as many of them as there is room for. *)
val receive : t -> now:float -> Url.t -> Http.Header.t -> unit

(** [find jar ~now url] is the name and the value of each cookie that a request for [url]
    carries, in this order: the ones for a longer path first, then the older ones. *)
val find : t -> now:float -> Url.t -> (string * string) list
