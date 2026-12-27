(** Files for browsers, such as style sheets, scripts and images.

    {[
      let assets = Static.load_exn ~at:"/assets" "public"

      let page _req =
        Kirin.html
          (Printf.sprintf {|<link rel="stylesheet" href="%s">|}
             (Static.url assets "app.css"))

      let () =
        Kirin.start @@ Kirin.static assets @@ Kirin.compress @@ Kirin.etag
        @@ Kirin.router [ Kirin.get "/" page ]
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
    [X-Content-Type-Options: nosniff] keeps browsers from taking a file for
    something else than its media type says. Everything else goes on to the next
    handler: other methods, names that are not there, and paths that are not below
    [at].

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

    {b Compressed forms.} Each text also has a form in every one of [codings] (default:
    [[ Compress.gzip ]]) that makes it smaller. A client gets the one that it likes best,
    as {!Compress.accepted} says. One that has another of them already, or the text as it is,
    from the time before you added a coding, gets a 304 for that.

    {b Memory.} At most [memory] bytes (default: 64 MiB) stay in memory: first all texts
    in the first coding, then in the next one, then the texts as they are, then the other
    files. The small ones come first. What does not fit is read from the disk while it is
    sent, and a text for which there was no room has no such form. The log says so, once.
    When a file on the disk is not the same as at the start any more, the request fails,
    because its URL promises the old content, and a response that has begun is cut. The error
    is in the log. What tells is the size of the file and the time of its last change: other
    content with the same two is not noticed, and on a disk in the network a change may be
    noticed some seconds late. So put the next release into a directory of its own.

    {b Time.} This returns when all files are read and hashed, and all texts compressed, one
    after the other. For each coding they are read once more. So the program starts later by
    the time that your codings take: with zstd and brotli that depends on the level, and the
    highest ones are slow. With [~codings:[]] nothing is compressed. Call it before the
    server starts.

    @param types the media types (default: {!Media_type.default})
    @param cache what a browser may do with the URL without the hash, for the name
      of a file (default: {!Cache_control.no_cache}). Some build tools put a hash
      into names themselves. Those files can have {!Cache_control.immutable}:
      {[
        fun name ->
          if String.starts_with ~prefix:"assets/" name then Cache_control.immutable
          else Cache_control.no_cache
      ]}
      A page such as [index.html] never can: it keeps its name when it changes, and
      browsers would show the old one for a year.
    @param for_one_user [true] when not everybody may see these files (default:
      [false]). Without it a CDN in front of the server keeps them, and gives them
      to anybody who has the URL. With it only browsers may keep them: every policy
      is the one of {!Cache_control.for_one_user}. See {!val-middleware}.
    @param hidden names such as [".well-known"] that are shown although they
      start with a dot
    @raise Invalid_argument if [at] is not a path that starts with a slash, or if two of
    [codings] have the same name. What the function of a coding raises goes through. *)
val load :
  ?types:Media_type.table ->
  ?cache:(string -> Cache_control.t) ->
  ?for_one_user:bool ->
  ?hidden:string list ->
  ?codings:Compress.coding list ->
  ?memory:int ->
  at:string ->
  string ->
  (t, error) result

(** The same.
    @raise Failure instead of an [Error]. *)
val load_exn :
  ?types:Media_type.table ->
  ?cache:(string -> Cache_control.t) ->
  ?for_one_user:bool ->
  ?hidden:string list ->
  ?codings:Compress.coding list ->
  ?memory:int ->
  at:string ->
  string ->
  t

(** {2 During a deployment}

    A page of the old release can ask a server of the new one for the file of
    before, and the other way round. That is a 404, and a page without its style
    until the user reloads it. The answer is not another version of the file: a
    service worker or a CDN could keep that under the wrong name for good. Whatever
    the next handler answers to such a name gets [Cache-Control: no-store], unless
    it has a policy already. So nobody remembers it.

    To avoid it, keep the files of the last release: copy each one into the
    directory of the new release under the name that it had in its URL, such as
    [app.3f2a9c1d.css]. {!val-urls} has all of them. The hash is the first 8 digits that
    [sha256sum app.css] prints.

    A reload only helps when the page is made again, and is not a 304 for what the
    browser has: see {!version}. *)

(** {1 Files that change}

    For the time of development, and for files that users upload. *)

(** [live ~at dir] looks into [dir] at each request. [dir] can also be made later.

    {!url} returns the name without a hash, so the same pages work with both. When
    the system does not let this program read a file, the request fails, and the
    reason is in the log.

    A file up to 64 KiB is read at once, and its version is its content. A larger one
    is read while it is sent, and its version is its size and its times on this
    machine. If another file takes its place just before it is sent, the request
    fails. If somebody writes over it while it is sent, this client can get a part of
    both. {!Fs_compat.save} puts a new file into its place instead. There are no compressed
    forms here. {!Kirin.compress} around it compresses the small texts for each request.

    {b Uploads.} A page or an SVG that a user uploads can run scripts, and they may
    do what every page of its host may do. So show uploads on a host of their own,
    or as downloads, with {!Response.attachment}. htmx puts a download into the page,
    where it runs as well, unless [Kirin_htmx.only_html] is around the router. *)
val live :
  ?types:Media_type.table ->
  ?cache:(string -> Cache_control.t) ->
  ?hidden:string list ->
  at:string ->
  string ->
  t

(** {1 URLs} *)

(** [url t name] is the URL of a file, for example of ["css/app.css"].
    @raise Invalid_argument if there is no such file. So a mistake shows at the
    start when the URL is computed there, or else when the page is first shown,
    and not as a dead link. *)
val url : t -> string -> string

(** [urls t] is the name and the URL of every file that {!load} has read, sorted by
    name, such as [("app.css", "/assets/app.3f2a9c1d.css")]. A service worker needs
    this list, and so does a script that copies the files for the next release. It is
    empty for {!live}. *)
val urls : t -> (string * string) list

(** [version t] is a text for all the URLs of [t]. It changes when one of the files
    does. A page that names these files is another page then, although its own content
    is the same, so this belongs into its tag: see {!Etag.weak}. The URLs of {!live}
    never change, and nor does their version. *)
val version : t -> string

(** {1 Handlers} *)

(** [middleware t next] answers for the files, and [next] for the rest.

    To show files to some users only, load them with [~for_one_user:true], and put this
    behind the check:
    {[
      let papers = Static.load_exn ~for_one_user:true ~at:"/members" "members"

      let members =
        Kirin.scope "/members" [ only_members ]
          [ Kirin.get "/*" (Static.middleware papers (fun _ -> Kirin.not_found ())) ]
    ]} *)
val middleware : t -> (Request.t -> Response.t) -> Request.t -> Response.t

(** [page t name] is a handler that answers every request with the file [name], in all
    its forms and with its policy. It is for an application that runs in one page and
    knows its paths itself:
    {[
      let files = Static.load_exn ~at:"/" "dist"

      let () =
        Kirin.start @@ Kirin.static files
        @@ Kirin.router
             [
               Kirin.get "/api/users" users;
               Kirin.get "/*" (Static.page files "index.html");
             ]
    ]}

    {b Files that are not there.} A path such as [/assets/app.3f2a9c1d.js], of another
    release, must not get the page: a browser would take it for the script, and a CDN
    would keep it under this name. So the answer is a 404 when the path ends like the
    name of a file. That is an ending for which the table of [t] has another media type
    than for the page, or a hash in the place where {!url} has it.

    An application can have such a path too, for example [/files/report.pdf] when it
    shows documents. When somebody opens it, the browser names the media type of the page
    in the Accept field, and gets the page. For the scripts and pictures of a page
    browsers do not do that. Both answers have [Cache-Control: no-store], because it
    depends on this field which one it is.
    @raise Invalid_argument if there is no such file when the handler is made. *)
val page : t -> string -> Request.t -> Response.t

(** [file path] is a handler for one file. It looks for the file at each request, and
    answers 404 when it is not there. The rest is as for {!live}.
    {[
      let routes =
        [ Kirin.get "/favicon.ico" (Kirin.file "public/favicon.ico");
          Kirin.get "/report" (fun req ->
            Kirin.file "/srv/report.pdf" req |> Kirin.attachment "보고서.pdf") ]
    ]}
    The program chooses the path. For names that come from a client, there is
    {!live}. Who may keep the file is up to {!Cache_control.middleware}.
    @param content_type for a name that does not say it (default: from
      {!Media_type.default})
    @raise Invalid_argument if [content_type] cannot be sent. *)
val file : ?content_type:string -> string -> Request.t -> Response.t
