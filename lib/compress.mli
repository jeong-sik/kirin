(* with module Zstd : sig val compress : level:int -> ?dict:string -> string -> string end *)
(** Smaller responses, for the clients that can read them.

    {[ Kirin.start @@ Kirin.static assets @@ Kirin.compress @@ Kirin.etag @@ routes ]}

    Kirin itself has gzip, because every browser knows it. [deflate] is two different
    formats on the wire (RFC 9110, 8.4.1.2), and the others need a C library. An
    application that has such a library brings its {!type-coding} along. *)

(** {1 Codings} *)

(** A way to write a text with fewer bytes, and its name. *)
type coding

val gzip : coding

(** [coding name encode] has the [name] that stands in the fields of HTTP, such as ["zstd"]
    or ["br"], and writes a text with [encode]. With the package [zstd]:
    {[
      let zstd level = Compress.coding "zstd" (fun text -> Zstd.compress ~level text)

      (* Compressed once, when the program starts *)
      let assets =
        Static.load_exn ~codings:[ zstd 19; Compress.gzip ] ~at:"/assets" "public"

      (* Compressed again for each response *)
      let smaller = Compress.middleware ~codings:[ zstd 3; Compress.gzip ]
    ]}
    Keep {!gzip} in the list: browsers take the other two with HTTPS only, and some clients
    do not know them.

    Several domains and threads can call [encode] at the same time. It must not use Eio,
    and it always goes on to its end, also when the client has left.
    @raise Invalid_argument if [name] is not a token (RFC 9110, 5.6.2), or is ["*"] or
    ["identity"], which stand for something else. *)
val coding : string -> (string -> string) -> coding

(** {1 Responses} *)

(** [middleware handler] compresses a response when it is worth it: its media
    type gets smaller (see {!Media_type.compresses}), its body has at least
    [min_size] bytes (default: 1024), and the client takes one of [codings] (default:
    [[ gzip ]]). When it takes several, it gets the one that it likes best. Browsers like
    all of theirs the same, and get the first one of the list. It leaves alone

    - a stream, because its first bytes should not wait for later ones,
    - a {{!Response.problem}problem}, because its text is written later, and is short.
      A page that {!Middleware.on_problem} makes inside of this one is a page,
    - a response with a Content-Encoding, with [Cache-Control: no-transform], or
      with the status 204, 206 or 304,
    - a body that the coding does not make smaller,
    - a body for which the function of a {!val-coding} raises. The log has the exception.

    A client that forbids the body as it is, with [identity;q=0], gets it all the same when
    there is nothing else for it. An error would not help it.

    Caches learn from [Vary: Accept-Encoding] that another client would get
    another answer, also when this client got the body as it is. A 304 has it too.

    {b Tags.} Each form of a page has a tag of its own: ["abc"] is ["abc-gzip"] with gzip
    and ["abc-zstd"] with zstd, and [W/"abc"] is [W/"abc-gzip"]. The handler does not have
    to know that. When a client sends back the tag of a compressed page, the handler
    sees both, and a 304 names the one that the client has. That can be another form than
    the one that it would get now, as long as it still takes it. So [middleware] goes
    around {!Conditional.middleware}, as in the line at the top.
    The files of {!Static} have all of this already, so they can stay outside.

    The tag of a compressed page is strong when the one of the page is. That promises a
    little too much: a page that is compressed again has the same content, but it can have
    other bytes. Only somebody who puts parts of two copies together would notice, and
    [middleware] sends no parts of a compressed page.

    {b Parts.} There are parts of the plain page only. A client that has the beginning of a
    compressed one could not use them, so it gets all of the page. It says what it has with
    a tag in [If-Range] or in [If-Match]. A date in [If-Unmodified-Since] does not say which
    form that is, so there this goes for each client that takes one of [codings]. In the
    last two cases the handler does not see the [Range] of the request.

    Content-Digest and Repr-Digest (RFC 9530) are about the bytes that the handler has made,
    and so are the older Digest and Content-MD5. A compressed response is without them.

    {b Time.} A body of up to 64 KiB is compressed at once, and nothing else runs on this
    domain in the meantime. While a longer one is compressed, other requests go on:

    - gzip takes steps of 64 KiB. When the client leaves, it stops after one of them.
    - The function of another coding runs in a thread, and always to its end. This helps the
      others if it lets go of the lock of OCaml while it works, as functions of a C library
      can. As many of them work at the same time as the machine has cores, and the next one
      waits in line.
    - With a [pool], both are done on another domain, and need no thread.

    {b Secrets.} Text that is there twice makes a compressed body shorter. So a
    page that shows a secret, such as a key, and also text from the request gets
    shorter when that text is the beginning of the secret. Somebody who can make
    the browser of a user ask for the page, and can see the lengths, finds the
    secret letter by letter. This attack is called BREACH. Send such a page with
    [Cache-Control: no-transform]. Then a CDN does not compress it either.
    @raise Invalid_argument if two of [codings] have the same name. *)
val middleware :
  ?codings:coding list ->
  ?min_size:int ->
  ?types:Media_type.table ->
  ?pool:Eio.Executor_pool.t ->
  (Request.t -> Response.t) ->
  Request.t ->
  Response.t

(** {1 Forms that are kept}

    {!val-middleware} compresses a body again for each response. {!Static} keeps the forms of
    its files, and an application can do the same with a text that it sends often. *)

(** [accepted req codings] are those of [codings] that the client takes, the one that it
    likes best first. The others follow, and those that it likes the same stay in the order
    of the list. There are none when it likes the body better as it is (RFC 9110,
    12.5.3). *)
val accepted : Request.t -> coding list -> coding list

(** [encode coding text] is [text] in this coding. {!gzip} always makes the same bytes of
    the same text. Nothing else runs on this domain in the meantime. What the function of a
    {!val-coding} raises goes through. *)
val encode : coding -> string -> string

(** [name coding] is what [Content-Encoding] says, in lower case. *)
val name : coding -> string

(**/**)

(** The same list, for {!Static}.
    @raise Invalid_argument if two of them have the same name. *)
val distinct : coding list -> coding list
