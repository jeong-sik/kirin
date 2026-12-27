(* with
   type post = { revision : int }
   module Posts : sig val find : 'db -> string -> post end *)
(** Answers that depend on what the client already has (RFC 9110, 13 and 14).

    A browser that has shown a page before sends the tag of what it has. A 304
    without a body tells it that nothing has changed. A program that wants to
    change something can send the tag of what it has read, and gets a 412 when
    somebody else was faster. And a download that was cut off can go on where it
    stopped.

    {!val-middleware} does this for responses that are ready. It compares all of the
    page, so its 304 is always right. A handler that knows the version before it has
    made the response saves the work too, with {!respond}. Then the tag has to name
    everything that the page is made of, see {!Etag.weak}:
    {[
      let show db req =
        let post = Posts.find db (Kirin.param "id" req) in
        Conditional.respond req
          ~etag:(Etag.weak [ string_of_int post.revision; release ])
          (fun () -> Kirin.html (page post))
    ]} *)

(** [respond req ~etag build] answers for something whose current version has the
    tag [etag], or was changed last at [last_modified], in seconds since the
    epoch. For a page that is the latest change to anything in it, also to the
    program.

    {b GET and HEAD.} A client that has this version gets a 304, and [build] does
    not run. Otherwise the answer is the response of [build]. If that is a 200, it
    gets the tag and the date, and a client that asks for a part of its body gets
    a 206 with that part.

    {b Headers.} A cache takes the fields of a 304 over in place of the ones that it
    has. So what tells it how long and for whom it may keep the page has to be in both
    answers. That is what [headers] are for. They replace the ones of [build]:
    {[
      let show db req =
        let post = Posts.find db (Kirin.param "id" req) in
        let accepted = Option.value (Kirin.header "accept-language" req) ~default:"" in
        let locale = I18n.detect_locale catalogue accepted in
        Conditional.respond req
          ~etag:(Etag.weak [ string_of_int post.revision; release; locale ])
          ~headers:[ "Vary", "Accept-Language" ]
          (fun () -> Kirin.html (page ~locale post))
    ]}
    If the 200 of [build] has a Cache-Control, a Content-Location, an Expires or a Vary
    that is not in [headers], a 304 would be wrong. The same holds for a
    Content-Security-Policy and an X-Frame-Options, because {!Security_headers} gives a
    response without one its own. Then the 200 goes out without the tag and the date, so
    that nobody can ask with them, and the log names the field, once until the program
    ends. What a middleware around this handler adds to every response is no problem: it
    sees the 304 too.

    {b PUT, PATCH, DELETE and POST.} [build] makes the change. It runs only when
    the client named this version, or none at all. Otherwise the answer is a 412.
    The response of [build] stays as it is, because it is about the new version.
    Between the look at the version and the change somebody else can be faster:
    do both in one transaction.

    Without [etag] and [last_modified] there is nothing yet. Then a PUT with
    [If-None-Match: *] may create it, which is a 412 when it is there:
    {[
      let put db req =
        let id = Kirin.param "id" req in
        let current = find_document db id in
        Conditional.respond req ?etag:(Option.map version current) (fun () ->
          write_document db id (Request.body req);
          Response.empty `No_content)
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
