(** Responses with gzip, for the clients that take it.

    gzip is the only coding here, because every browser knows it. [deflate] is
    two different formats on the wire (RFC 9110, 8.4.1.2), and the others need a
    C library. *)

(** [middleware handler] compresses a response when it is worth it: its media
    type gets smaller (see {!Media_type.compresses}), its body has at least
    [min_size] bytes (default: 1024), and the client accepts gzip. It leaves alone

    - a stream, because its first bytes should not wait for later ones,
    - a {{!Response.problem}problem}, because its text is written later, and is short.
      A page that {!Middleware.on_problem} makes inside of this one is a page,
    - a response with a Content-Encoding, with [Cache-Control: no-transform], or
      with the status 204, 206 or 304,
    - a body that gzip does not make smaller.

    Caches learn from [Vary: Accept-Encoding] that another client would get
    another answer, also when this client got the body as it is. A 304 has it too.

    {b Tags.} Two forms of a page have two tags: ["abc"] is ["abc-gzip"] for the
    compressed one, and [W/"abc"] is [W/"abc-gzip"]. The handler does not have to
    know that. When a client sends back the tag of a compressed page, the handler
    sees both, and a 304 names the one that the client has. So [middleware] goes
    around {!Conditional.middleware}:
    {[ Kirin.start @@ Kirin.static assets @@ Kirin.compress @@ Kirin.etag @@ routes ]}
    The files of {!Static} have all of this already, so they can stay outside.

    A Content-Digest and a Repr-Digest are about the bytes that the handler has made
    (RFC 9530). A compressed response is without them.

    {b Time.} A body of up to 64 KiB is compressed at once. A longer one is done
    in steps of 64 KiB, and other requests go on in between, or on another domain
    if there is a [pool].

    {b Secrets.} Text that is there twice makes a compressed body shorter. So a
    page that shows a secret, such as a key, and also text from the request gets
    shorter when that text is the beginning of the secret. Somebody who can make
    the browser of a user ask for the page, and can see the lengths, finds the
    secret letter by letter. This attack is called BREACH. Send such a page with
    [Cache-Control: no-transform]. Then a CDN does not compress it either. *)
val middleware :
  ?min_size:int ->
  ?types:Media_type.table ->
  ?pool:Eio.Executor_pool.t ->
  (Request.t -> Response.t) ->
  Request.t ->
  Response.t

(** [accepts req] is [true] when the request allows gzip in its Accept-Encoding
    (RFC 9110, 12.5.3), and does not like the body better as it is. *)
val accepts : Request.t -> bool

(** [gzip text] is [text] in the format of gzip. The same text always gives the
    same bytes. Nothing else runs on this domain in the meantime. *)
val gzip : string -> string
