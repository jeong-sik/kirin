(** Answers that depend on what the client already has (RFC 9110, 13 and 14).

    A browser that has shown a page before sends the tag of what it has. A 304
    without a body tells it that nothing has changed. A program that wants to
    change something can send the tag of what it has read, and gets a 412 when
    somebody else was faster. And a download that was cut off can go on where it
    stopped.

    {!val-middleware} does this for responses that are ready. A handler that knows
    the version before it has made the response uses {!respond}:
    {[
      let show db req =
        let post = Posts.find db (Kirin.param "id" req) in
        Conditional.respond req ~etag:(Etag.weak post.revision) (fun () ->
          Kirin.html (page post))
    ]} *)

(** [respond req ~etag build] answers for something whose current version has the
    tag [etag], or was changed last at [last_modified], in seconds since the
    epoch.

    {b GET and HEAD.} A client that has this version gets a 304, and [build] does
    not run. Otherwise the answer is the response of [build]. If that is a 200, it
    gets the tag and the date, and a client that asks for a part of its body gets
    a 206 with that part. [headers] are for the 200 and the 304 alike: a cache
    takes Cache-Control and Vary over from a 304. They replace the ones of [build].

    {b PUT, PATCH, DELETE and POST.} [build] makes the change. It runs only when
    the client named this version, or none at all. Otherwise the answer is a 412.
    The response of [build] stays as it is, because it is about the new version.
    Between the look at the version and the change somebody else can be faster:
    do both in one transaction.

    Without [etag] and [last_modified] there is nothing yet. Then a PUT with
    [If-None-Match: *] may create it, which is a 412 when it is there:
    {[
      let put db req =
        let current = Documents.find db (Kirin.param "id" req) in
        Conditional.respond req ?etag:(Option.map version current) (fun () -> ...)
    ]}

    Ask first whether the client may see it at all: a 304 tells that it is there.
    @raise Invalid_argument if [headers] has one that cannot be sent. *)
val respond :
  ?etag:Etag.t ->
  ?last_modified:float ->
  ?headers:(string * string) list ->
  Request.t ->
  (unit -> Response.t) ->
  Response.t

(** [middleware handler] looks at the responses with status 200 to GET and HEAD.
    It takes the version from their ETag and Last-Modified. A response without an
    ETag gets the one of its body, unless the body is a stream or empty. Then a
    client that has this version gets a 304, and one that asks for a part gets a
    206. A stream is never sent in parts.

    [handler] runs each time. This saves the way to the client, not the work. *)
val middleware : (Request.t -> Response.t) -> Request.t -> Response.t
