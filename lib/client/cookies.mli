(** The cookies of one visitor, kept and sent as a browser does it
    (draft-ietf-httpbis-rfc6265bis-22, §5.7 and §5.8). There are no scripts here for which
    [HttpOnly] would matter.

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

(** What has caused a request. *)
type from =
  | Same_site  (** A page of the same site, or nobody but the user, who typed the address. *)
  | Link  (** A page of another site, which leads to this one with a method that only reads. *)
  | Cross_site  (** A page of another site, in any other way: a form with [POST], a script. *)

(** [find jar ~now ~from url] is the name and the value of each cookie that a request for
    [url] carries, in this order: the ones for a longer path first, then the older ones.
    [Link] leaves out the ones that are [SameSite=Strict], and [Cross_site] all that are not
    [SameSite=None]. A cookie without the attribute counts as [SameSite=Lax]. The draft lets
    a browser send that one with a [POST] of another site for two minutes; this does not. *)
val find : t -> now:float -> from:from -> Url.t -> (string * string) list

(** [same_site a b] is [true] when the last two labels of both hosts are equal, or the whole
    hosts if one is an address or has a single label. A browser knows that everybody can have
    a name below ["co.uk"], and has two sites where this has one, never the other way round.

    The scheme does not count, although a site has one in the HTML standard. When somebody
    types an address with [http] and is led to [https], Chromium and the released Firefox
    send all cookies there, and a redirect in here is like that. *)
val same_site : Url.t -> Url.t -> bool
