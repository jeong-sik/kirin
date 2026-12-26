(** Files for browsers, such as style sheets, scripts and images.

    {[
      let assets = Static.load_exn ~at:"/assets" "public"

      let page _req =
        Kirin.html
          (Printf.sprintf {|<link rel="stylesheet" href="%s">|}
             (Static.url assets "app.css"))

      let () =
        Kirin.start @@ Kirin.static assets @@ Kirin.router [ Kirin.get "/" page ]
    ]}

    {!url} returns [/assets/app.3f2a9c1d.css]. The name contains the beginning of
    the SHA-256 of the file, so this URL never shows anything else. Browsers keep
    it for a year without asking. When the file changes, the pages name another
    URL.

    A file also has the URL without the hash, for the names that nobody can
    compute, such as the ones in a style sheet. Browsers ask each time whether it
    is still the same, unless [cache] says something else.

    {2 What a request gets}

    GET and HEAD get a file with its media type, an ETag and [Accept-Ranges]. A
    client that has the file gets a 304, and one that asks for a part gets a 206.
    Everything else goes on to the next handler: other methods, names that are not
    there, and paths that are not below [at].

    A path that ends in a slash is the [index.html] of that directory. Without the
    slash it is a redirect to it.

    Some files are never shown, as if they were not there: a name with a part that
    starts with a dot, such as [.env] or [.git/config], unless that part is in
    [hidden], and a link that leads out of the directory.

    A value of type {!t} does not change, and every domain can use it. *)

type t

(** {1 Files that stay the same}

    For the files that belong to a release. *)

type error = {
  path : string;
  reason : string;  (** Such as ["Permission denied"]. *)
}

val error_to_string : error -> string

(** [load ~at dir] reads the files in [dir] and in the directories below it. They
    are for the URLs below [at], such as ["/assets"] or ["/"].

    {b Memory.} Files stay in memory until there are [memory] bytes of them
    (default: 64 MiB), the small ones first. Text is also there with gzip, which
    counts too, and goes to the clients that take it. The other files are read
    from the disk while they are sent. When one of them is not the same as at the
    start any more, the request fails, because its URL promises the old content.
    The error is in the log.

    {b Time.} This takes as long as reading, hashing and compressing the files, so
    call it before the server starts.

    @param types the media types (default: {!Media_type.default})
    @param cache what a browser may do with the URL without the hash, for the name
      of a file (default: {!Cache_control.no_cache}). A build tool that puts
      hashes into names itself can have {!Cache_control.immutable} here.
    @param hidden names such as [".well-known"] that are shown although they
      start with a dot
    @raise Invalid_argument if [at] is not a path that starts with a slash. *)
val load :
  ?types:Media_type.table ->
  ?cache:(string -> Cache_control.t) ->
  ?hidden:string list ->
  ?memory:int ->
  at:string ->
  string ->
  (t, error) result

(** The same.
    @raise Failure instead of an [Error]. *)
val load_exn :
  ?types:Media_type.table ->
  ?cache:(string -> Cache_control.t) ->
  ?hidden:string list ->
  ?memory:int ->
  at:string ->
  string ->
  t

(** {2 During a deployment}

    A page of the old release can ask a server of the new one for the file of
    before, and the other way round. That is a 404, and a page without its style
    until the user reloads it. The answer is not another version of the file: a
    service worker or a CDN could keep that under the wrong name for good. Such a
    404 has [Cache-Control: no-store], so that nobody remembers it.

    To avoid it, keep the files of the last release: copy each one into the
    directory of the new release under the name that it had in its URL, such as
    [app.3f2a9c1d.css]. The hash is the first 8 digits that [sha256sum app.css]
    prints. *)

(** {1 Files that change}

    For the time of development, and for files that users upload. *)

(** [live ~at dir] looks into [dir] at each request. [dir] can also be made later.

    {!url} returns the name without a hash, so the same pages work with both. The
    version of a file is its size and its times on this machine. Nothing is
    compressed. When the system does not let this program read a file, the request
    fails, and the reason is in the log.

    {b Uploads.} A page or an SVG that a user uploads can run scripts, and they may
    do what every page of its host may do. So show uploads on a host of their own,
    or as downloads, with {!Response.attachment}. *)
val live :
  ?types:Media_type.table ->
  ?cache:(string -> Cache_control.t) ->
  ?hidden:string list ->
  at:string ->
  string ->
  t

(** {1 Use} *)

(** [url t name] is the URL of a file, for example of ["css/app.css"].
    @raise Invalid_argument if there is no such file. So a mistake shows at the
    start when the URL is computed there, or else when the page is first shown,
    and not as a dead link. *)
val url : t -> string -> string

(** [middleware t next] answers for the files, and [next] for the rest. To show
    the files to some users only, use [middleware t (fun _ -> Kirin.not_found ())]
    as the handler of a route. *)
val middleware : t -> (Request.t -> Response.t) -> Request.t -> Response.t

(** {1 One file} *)

(** [file path] is a handler for one file, which is read while it is sent. It looks
    for the file at each request, and answers 404 when it is not there. Ranges and
    ETag work as above.
    {[
      Kirin.get "/favicon.ico" (Kirin.file "public/favicon.ico");
      Kirin.get "/report" (fun req ->
        Kirin.file "/srv/report.pdf" req |> Kirin.attachment "보고서.pdf")
    ]}
    The program chooses the path. For names that come from a client, there is
    {!live}. Who may keep the file is up to {!Cache_control.middleware}.
    @param content_type for a name that does not say it (default: from
      {!Media_type.default})
    @raise Invalid_argument if [content_type] cannot be sent. *)
val file : ?content_type:string -> string -> Request.t -> Response.t
