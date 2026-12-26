(** Reverse proxies in front of the server: a load balancer, a CDN, or nginx.

    They pass a request on over a connection of their own, and write into header
    fields who has asked them. A client can write the same fields. So they count
    only when the connection is from a proxy that is known:

    {[
      let app =
        Kirin.behind_proxies [ "10.0.0.0/8" ]
        @@ Kirin.router routes
    ]}

    @since 3.0.0
    @status stable *)

(** [trust ranges handler] gives [handler] the client, the scheme and the host that
    the proxies at the addresses in [ranges] have seen: {!Request.client},
    {!Request.scheme} and {!Request.host}. Put it around everything that looks at
    them. A request from another address goes to [handler] as it came.

    [client] is the field with the address of the client,
    ["X-Forwarded-For"] unless given. Every proxy adds the address that has asked
    it at the end of this list. So the list is read from its end, as long as the
    address is that of a proxy in [ranges]: what is further to the left, anybody may
    have made up. With a CDN in front of a load balancer, [ranges] needs the
    addresses of both. The external load balancer of Google Cloud adds two addresses,
    that of the client and then its own, so [ranges] needs that one too. A field with
    one address, such as ["CF-Connecting-IP"] or ["X-Real-IP"], can be given too.

    [scheme] is the field that says whether the client used HTTPS,
    ["X-Forwarded-Proto"] unless given. When several proxies have added to it, the entry
    at the place of the client counts. A proxy that replaces the field knows only how it
    was asked itself. So behind another proxy, it has to pass on the field as it came.

    [host] is the field with the host that the client has asked for, such as
    ["X-Forwarded-Host"]. It is not read unless given, because many proxies pass on
    the one of a client unseen. Of several entries the last one counts. It is better
    when the proxy leaves [Host] as it is.

    [id] is the field with the id that the proxy has given to the request, such as
    ["X-Request-Id"]. It becomes the {!Request.id}, so that the log of the proxy and that
    of the server call a request the same. It has to be 1 to 128 letters, digits and
    [-_.:;=/+@]: another one is not taken. No field is read unless given, because many
    proxies pass on the one of a client: then it could give all of its requests the same
    id, or that of somebody else.

    {b A proxy that clients can reach has to write each field that is read, or to
    remove it.} nginx, for one, passes on every field that its configuration does
    not name.

    A connection over a Unix socket counts as one from a proxy: only programs on the
    same machine that may open the file can make one. In a container, a proxy on the
    host has the address of the bridge, and not [127.0.0.1]. The first request that has
    the field [client], and comes from an address that is not in [ranges], writes a
    warning with this address into the log.

    A CDN serves the sites of many. Somebody else who is a customer there can
    send requests to your server through it, if your server is open to its
    addresses, and may write the fields as they like. A tunnel, or a certificate
    that the CDN shows, keeps them out.

    @raise Invalid_argument if one of [ranges] is not a {!Ip.range}, or a field has a
    name that no field can have. *)
val trust :
  ?client:string ->
  ?scheme:string ->
  ?host:string ->
  ?id:string ->
  string list ->
  (Request.t -> Response.t) ->
  Request.t ->
  Response.t

(** [canonical site handler] sends everybody to one address: who asks for [site]
    without HTTPS, or for one of the hosts in [from], gets a 308 to the same path
    there. A browser asks again before it uses the 308 another time.
    {[
      Kirin.canonical "https://example.com" ~from:[ "www.example.com"; "example.org" ]
    ]}
    All other requests go to [handler], also those for a host that is not named
    here: a health check asks for the address of the machine.

    It needs {!trust} around it to notice a client without HTTPS. As long as
    {!Request.scheme} is not known, only the host counts. For a server that nobody
    should use without HTTPS there is {!moved_to}.

    @raise Invalid_argument if [site] is not a scheme and a host, such as
    ["https://example.com"], or one of [from] is not a host, or that of [site]. *)
val canonical :
  ?from:string list -> string -> (Request.t -> Response.t) -> Request.t -> Response.t

(** [moved_to site] is a handler that sends everybody to the same path at [site], with a
    308 as {!canonical} does. It is for the port of HTTP when the site has HTTPS:
    {[ Kirin.run ~sw ~env ~host:"0.0.0.0" ~port:80 (Kirin.moved_to "https://example.com") ]}
    @raise Invalid_argument if [site] is not a scheme and a host. *)
val moved_to : string -> Request.t -> Response.t
