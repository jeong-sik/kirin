(** Which pages of other sites may read the responses of this server (cross-origin
    resource sharing, a part of the {{:https://fetch.spec.whatwg.org/}Fetch
    standard}).

    {[
      let app =
        Kirin.cors (`Only [ "https://app.example.com" ])
        @@ Kirin.logger
        @@ Kirin.router routes
    ]}

    A browser lets a page read only what comes from its own origin, unless the server
    says otherwise. That protects the user of the browser and not the server: other
    programs do not ask, and a page may always send what a form can send, also
    without being allowed to read the response.

    @since 3.0.0
    @status stable *)

(** Pages from these origins, such as ["https://example.com"], with the port if it is
    not the usual one, or all pages. *)
type origins = [ `Only of string list | `Any ]

(** [allow origins handler] lets the pages of [origins] read all responses of
    [handler], also errors.

    Before it sends something that no form can send, such as a [DELETE] or a body with
    the type [application/json], a browser asks the server. When a page of [origins]
    asks, the answer is made here and [handler] is not called. The page may use the
    method and the header fields that it asks for: which of them a route takes, the
    route decides. There are no cookies and no [Authorization] in this question. So put
    a middleware that wants to know who is there inside of this one, and not around it.

    A form can send the text of a JSON value too, only with another type, such as
    [text/plain], and nobody asks then. So a handler that takes JSON is safe from the
    pages of others when it looks at the [Content-Type].

    The request of another page goes to [handler], and the browser keeps the response
    from that page. A line in the log says so.

    It can be around some routes only, in {!Router.scope} or {!Router.through}.

    @param credentials whether a page may send its request with the cookies of the
    user and read the response, as with [fetch(url, { credentials: "include" })]
    (default: [false]). For a page of another site, the cookie needs [SameSite=None]
    too.
    @param expose the header fields of a response that a page may read, apart from
    [Cache-Control], [Content-Language], [Content-Length], [Content-Type],
    [Expires], [Last-Modified] and [Pragma].
    @param max_age how many seconds a browser may keep the answer to its question
    (default: 7200, and Chromium keeps none for longer).

    @raise Invalid_argument if one of the [origins] is none, or is ["null"], which
    every page can have; for [`Any] with [credentials], because then every page could
    read what belongs to the user, and browsers refuse it; if one of [expose] is no
    name of a field; if [max_age] is less than 0 or not a number. *)
val allow :
  ?credentials:bool ->
  ?expose:string list ->
  ?max_age:float ->
  origins ->
  Middleware.t
