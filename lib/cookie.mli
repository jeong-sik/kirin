(** Cookies.

    A cookie is declared once, with its name and attributes. The declaration
    is what sets, reads and deletes it:

    {[
      let theme = Cookie.make ~max_age:(30 * 24 * 3600) "theme"

      let dark _req = Response.redirect "/" |> Cookie.set theme "dark"
      let page req = render ~theme:(Cookie.get theme req)
      let reset _req = Response.redirect "/" |> Cookie.delete theme
    ]}

    Declarations are immutable, and any domain may use them.

    A browser tells cookies apart by name, domain and path. When a release
    changes the domain or the path of a declaration, it declares another
    cookie: browsers keep the one of before and send both. {!get} may then
    return the value of before, and {!delete} does not remove it. So give the
    cookie a new name as well, or delete it with the old declaration too,
    wherever the new one is set or deleted:

    {[
      let old_theme = Cookie.make "theme"
      let theme = Cookie.make ~domain:"example.com" "theme"

      let dark _req =
        Response.redirect "/" |> Cookie.delete old_theme |> Cookie.set theme "dark"
    ]}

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
    name as RFC 1123 defines it, which has no leading dot and no underscore; a
    [path] that does not start with [/] or has a [;], a control character or a
    non-ASCII one; a [max_age] of zero or less;
    [same_site:`None] or a [__Secure-] name with [secure:false]; a [__Host-]
    name with [secure:false], a [domain] or a [path] other than [/]; an
    [__Http-] or [__Host-Http-] name with [secure:false] or
    [http_only:false]. *)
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

    When the request carries the name more than once, [get] takes the first
    one. Which cookie of a browser that is, is not defined: RFC 6265 tells
    servers not to rely on the order. {!get_all} returns all of them. *)
val get : t -> Request.t -> string option

(** [get_all req] is the name and value of every cookie in the request, in the
    order sent. *)
val get_all : Request.t -> (string * string) list

(** [set cookie value resp] makes the browser store [value]. Any string is
    allowed: bytes that a cookie cannot carry are sent as [%XX], and {!get}
    turns them back.

    A later [set] or {!delete} of the same cookie (the same name, domain and
    path) on one response replaces the earlier one. Cookies with one name and
    different domains or paths keep a line each. RFC 6265bis tells servers not
    to send such lines together. This is an exception on purpose, because it is
    how a cookie moves: one line deletes the old one, and one sets the new one.

    A browser ignores a cookie whose name and encoded value are longer than
    4096 bytes together, and keeps the value it had. *)
val set : t -> string -> Response.t -> Response.t

(** [delete cookie resp] makes the browser forget the cookie. One with the same
    name and another domain or path stays. *)
val delete : t -> Response.t -> Response.t

(** Cookies that the client can read but not change.

    The browser gets the value, the time it was set, how long it is valid, and
    an HMAC-SHA256 over these and the name of the cookie. A value is accepted
    only under the name it was set for, and only for that long, also from a
    client that keeps it longer than it should.

    {[
      let key = Cookie.Signed.key (Sys.getenv "COOKIE_KEY")
      let login = Cookie.Signed.make ~key ~valid_for:3600 "__Host-login"

      let log_in user_id = Response.redirect "/" |> Cookie.Signed.set login user_id
      let log_out _req = Response.redirect "/" |> Cookie.Signed.delete login

      let page req =
        match Cookie.Signed.get login req with
        | Ok user_id -> show user_id
        | Error (`Missing | `Invalid | `Expired) -> Response.redirect "/login"
    ]}

    The value is not encrypted: whoever holds the cookie can read it. A copy
    of the cookie that was taken before {!delete} stays valid until its time is
    over. A login that must end at once needs a record on the server. *)
module Signed : sig
  (** The key that signs, and others that are accepted as well. *)
  type key

  (** [key secret] signs with [secret], which is random and at least 32 bytes
      long; [openssl rand -hex 32] prints one. Whoever knows it can sign any
      value, so it stays out of the source code. It signs cookies and nothing
      else. [Kirin_auth.Csrf] needs a secret of its own: its tokens sign text
      that the client chose, which can be made to look like a cookie.

      [previous] holds keys that are accepted but do not sign. Replacing a key
      takes three releases. Then nobody is logged out, not even while servers
      of two releases run side by side:
      + Add the new key to [previous].
      + Sign with the new key, and put the old one into [previous].
      + Drop the old key, once the values that it signed are no longer valid.

      @raise Invalid_argument if a key is shorter than 32 bytes. *)
  val key : ?previous:string list -> string -> key

  (** A declared signed cookie. *)
  type t

  (** [make ~key ~valid_for name] declares a cookie. The server accepts a value
      for [valid_for] seconds after it was set. The options are those of
      {!Cookie.make}. So [max_age] is how long the browser keeps the cookie, and
      without it the browser forgets the cookie when it closes.

      When a release changes [valid_for], the shorter time counts for the
      values that browsers hold already. A shorter one ends them earlier, and a
      longer one does not prolong them.
      @raise Invalid_argument where {!Cookie.make} does, and for a [valid_for]
      of zero or less. *)
  val make :
    ?domain:string ->
    ?path:string ->
    ?max_age:int ->
    ?secure:bool ->
    ?http_only:bool ->
    ?same_site:[ `Strict | `Lax | `None ] ->
    key:key ->
    valid_for:int ->
    string ->
    t

  (** [get cookie req] is the value that {!set} was given.
      - [`Missing]: the request does not carry the cookie.
      - [`Expired]: the signature is right, but the time is over. This is also
        the answer when the clock of the server that set the value was more
        than five minutes ahead.
      - [`Invalid]: the text was changed, was set for another name, or is
        signed with a key that [key] does not hold.

      When the request carries the name more than once, the valid value that
      was set last is taken. So a cookie without a valid signature does not hide
      the real one, whoever planted it. A valid one can: somebody who has an
      account can plant their own cookie from another subdomain, and the victim
      then uses that account. A name that starts with [__Host-] prevents it,
      because browsers accept such a cookie from this host only.

      [clock] tells the time. The default is {!Time_compat}, which the server
      sets. *)
  val get :
    ?clock:_ Eio.Time.clock ->
    t ->
    Request.t ->
    (string, [ `Missing | `Invalid | `Expired ]) result

  (** [set cookie value resp] makes the browser store [value], signed. The
      limits of {!Cookie.set} apply; the signature and the times take about 60
      bytes of the 4096. *)
  val set : ?clock:_ Eio.Time.clock -> t -> string -> Response.t -> Response.t

  (** [delete cookie resp] makes the browser forget the cookie, as
      {!Cookie.delete} does. *)
  val delete : t -> Response.t -> Response.t
end
