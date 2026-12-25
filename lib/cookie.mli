(** Cookies.

    A cookie is declared once, with its name and attributes. The declaration
    is what sets, reads and deletes it:

    {[
      let theme = Cookie.make ~max_age:(30 * 24 * 3600) "theme"

      let choose req = Cookie.set theme (Request.param "name" req) (Response.redirect "/")
      let page req = render (Cookie.get theme req)
      let reset _req = Cookie.delete theme (Response.redirect "/")
    ]}

    Declarations are immutable, and any domain may use them.

    @since 1.0.0
    @status stable *)

(** A declared cookie. *)
type t

(** [make name] declares the cookie [name]. Without options the browser sends
    it to the host that set it, for every path, over HTTPS only, hides it from
    JavaScript ([HttpOnly]), leaves it out of requests that other sites
    trigger, except when the user follows a link ([SameSite=Lax]), and forgets
    it when it closes.

    - [domain] sends it to the subdomains of [domain] as well.
    - [path] sends it for [path] and what is below it only.
    - [max_age] keeps it for that many seconds. Browsers cap this;
      RFC 6265bis recommends a cap of 400 days.
    - [secure:false] is for development over plain HTTP: a browser drops a
      [Secure] cookie that arrives there. Some browsers make an exception for
      [localhost].
    - [http_only:false] lets JavaScript read and change it.

    A name that starts with [__Host-] makes browsers refuse the cookie unless
    this very host set it over HTTPS, so another subdomain cannot plant one.

    Declare cookies when the program starts, so that a mistake shows there.

    @raise Invalid_argument for a declaration that no browser would honour:
    a [name] that is empty or has characters outside the token set of RFC 9110
    (letters, digits and [!#$%&'*+-.^_`|~]); a [domain] that is not a host
    name; a [path] that does not start with [/] or has a [;], a control
    character or a non-ASCII one; a [max_age] of zero or less;
    [same_site:`None] or a [__Secure-] name with [secure:false]; a [__Host-]
    name with [secure:false], a [domain] or a [path] other than [/]. *)
val make :
  ?domain:string ->
  ?path:string ->
  ?max_age:int ->
  ?secure:bool ->
  ?http_only:bool ->
  ?same_site:[ `Strict | `Lax | `None ] ->
  string ->
  t

(** [get cookie req] is the value that {!set} was given, or [None] when the
    request does not carry the cookie. The value comes from the client, who
    can send anything.

    A request carries a name twice when the browser holds one cookie for this
    path or host and another for a wider one. The first is taken: browsers
    send the one with the longest path first. *)
val get : t -> Request.t -> string option

(** [get_all req] is the name and value of every cookie in the request, in the
    order sent. *)
val get_all : Request.t -> (string * string) list

(** [set cookie value resp] makes the browser store [value]. Any string is
    allowed: bytes that a cookie cannot carry are sent as [%XX], and {!get}
    turns them back.

    A later [set] or {!delete} of the same cookie (the same name, domain and
    path) on one response replaces the earlier one.

    A browser ignores a cookie whose name and encoded value are longer than
    4096 bytes together, and keeps the value it had. *)
val set : t -> string -> Response.t -> Response.t

(** [delete cookie resp] makes the browser forget the cookie. *)
val delete : t -> Response.t -> Response.t

(** {1 Signed Cookies} *)

(** [set_secret key] sets the HMAC signing key (min 32 characters).
    @raise Failure if the key is too short. *)
val set_secret : string -> unit

(** [sign value] produces an HMAC-SHA256 signature for the given value.
    @raise Failure if the secret key is not set. *)
val sign : string -> string

(** [verify signed_value] verifies and extracts the original value
    from a signed cookie. Returns [None] if verification fails. *)
val verify : string -> string option

(** [get_signed cookie req] retrieves and verifies a signed cookie. *)
val get_signed : t -> Request.t -> string option

(** [set_signed cookie value resp] sets a signed cookie on the response. *)
val set_signed : t -> string -> Response.t -> Response.t
