(** The names under which a server is asked.

    A client says in [Host] which server it means, and it can say anything. {!only} lets
    a server answer to its own names alone:

    {[
      let app = Kirin.hosts [ "localhost" ] @@ Kirin.router routes
    ]}

    {b A server that asks nobody who they are needs this}: a tool on the machine of a
    developer, or a service in an internal network. A page of somebody else can reach it
    through the browser of whoever looks at that page. The page asks its own host name,
    and a moment later this name leads to the server (DNS rebinding). The browser takes
    the server for the site of the page then, and lets the page read every response.
    {!Cross_origin}, {!Cors} and the origins of a {!Websocket} see nothing strange, as
    all of them ask whether the page is from this site. Only [Host] still has the name
    of the page.

    {b With HTTPS} a browser notices it, because the server has no certificate for that
    name. What is left there is a program that sends any [Host] it likes. The name would
    get into the links that a handler makes of {!Request.host}, and into the pages that
    a cache keeps for others.

    @since 3.0.0
    @status stable *)

(** [only names handler] gives a request to [handler] when its {!Request.host} is one of
    [names], with any port. The others get a 421 (Misdirected Request), which says that
    the client has reached the wrong server.

    ["localhost"] also stands for [127.0.0.1] and [[::1]]. Upper and lower case mean the
    same, and so do the ways to write an address of IPv6. A name with other letters than
    those of ASCII has to be here as browsers send it: ["xn--mller-kva.example"] for
    [müller.example].

    Put it around everything else, but inside of {!Proxies.trust} when that reads the
    host from a field. Some clients ask for the address of the machine, such as the
    health check of a load balancer. What they ask for belongs outside of it:
    {[
      let app =
        Kirin.router
          (Kirin.Health.routes health @ Kirin.through [ Kirin.hosts [ "example.com" ] ] routes)
    ]}

    @raise Invalid_argument if [names] is empty, or one of them is not a host name, an
    IPv4 address or an IPv6 address in brackets: ["https://example.com"],
    ["example.com:8000"], ["*.example.com"] and ["a.example,b.example"] are none. *)
val only : string list -> Middleware.t
