(** Requests that a page of another site makes a browser send.

    A browser adds the cookies of a site to every request for it, whichever page
    it comes from. So a form on any page could act in the name of somebody who is
    logged in here (cross-site request forgery). {!protect} refuses such
    requests:

    {[
      let app = Kirin.Cross_origin.protect (Kirin.router routes)
    ]}

    Forms need no token for it, and handlers need nothing at all.

    @since 3.0.0
    @status stable *)

(** [protect handler] answers 403 to a request that a page of another origin made
    a browser send. An origin is the scheme, the host and the port, so
    [https://blog.example.com] is another one than [https://example.com].

    GET, HEAD and OPTIONS always pass. {b So a handler for these methods must not
    change anything.} A WebSocket starts with a GET too, and {!Websocket.upgrade}
    looks at the origin itself. The other methods pass

    + if the page is from one of the [trusted] origins, such as
      ["https://admin.example.com"];
    + if the browser says in [Sec-Fetch-Site] that the page is from this origin,
      or that the user did it without a page;
    + if the browser does not send that field, but the host in [Origin] is the
      {!Request.val-host}. That is so for browsers from before 2023, and for a site
      without HTTPS;
    + if the request has neither field. Then no browser sent it, but a program,
      and programs do not carry the cookies of a user.

    {b Behind a proxy} that changes [Host], the third rule refuses requests from
    the site itself. Make the proxy pass [Host] on, tell {!Proxies.trust} in which
    field it writes the host, or put the origin of the site into [trusted].

    {b With [Referrer-Policy: no-referrer]} the third rule refuses the forms of the
    site itself as well: a browser then sends [Origin: null] with them. Such a site
    needs [same-origin] as its policy.

    {b What it does not stop:}

    - a browser from before 2020, or an extension that removes both fields.
      [SameSite=Lax], which is how {!Cookie.make} declares a cookie, helps there;
    - a browser from before 2023 for which somebody on the network answers in the
      place of [http://example.com]: its page passes the third rule for
      [https://example.com]. With the [https_for] of {!Security_headers.add} the
      browser never asks for the page without HTTPS;
    - a script on a page of this site itself;
    - a page whose own host name leads to this server (DNS rebinding). That
      matters on a developer's machine or in an internal network, and
      {!Hosts.only} stops it.

    An API for pages from everywhere, which knows its callers by a token that they
    put into the request, and not by a cookie, needs no protection. Wrap the other
    routes only.

    The 403 is a {!Response.problem}: a {!Middleware.on_problem} around [protect]
    decides how it looks. In the log, the line about the request says which page it was
    from, and for which host it came.

    The rules are those of [CrossOriginProtection] in Go's [net/http].

    @raise Invalid_argument if one of [trusted] is not an origin, such as the
    address of a page, ["https://*.example.com"] or ["null"]. *)
val protect :
  ?trusted:string list -> (Request.t -> Response.t) -> Request.t -> Response.t
