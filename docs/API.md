# Kirin API Reference

Complete API documentation for the Kirin OCaml web framework.

## Table of Contents

- [Core Types](#core-types)
- [Server](#server)
- [Request](#request)
- [Typed Input](#typed-input)
- [Response](#response)
- [Router](#router)
- [Middleware](#middleware)
- [Static Files](#static-files)
- [Cookies](#cookies)
- [Passwords](#passwords)
- [Templates](#templates)
- [Internationalization](#internationalization)
- [WebSocket](#websocket)
- [Server-Sent Events](#server-sent-events)
- [Multipart Forms](#multipart-forms)
- [Caching](#caching)
- [Compression](#compression)
- [Rate Limiting](#rate-limiting)
- [Database](#database)
- [React Integration](#react-integration)

---

## Core Types

```ocaml
(** Handler: Direct-style function from request to response *)
type handler = Request.t -> Response.t

(** Middleware: Handler transformer *)
type middleware = handler -> handler

(** Route definition *)
type route = Router.route
```

---

## Server

### `Kirin.start`

Start the HTTP server.

```ocaml
val start : ?port:int -> ?limits:Limits.t -> ?domains:int -> handler -> unit
```

**Parameters:**
- `?port` - Port number (default: 8000)
- `?limits` - Times and sizes, see [Limits](#limits)
- `?domains` - How many domains serve requests (default: one per core)
- `handler` - Request handler (typically a router)

**Example:**
```ocaml
let () = Kirin.start ~port:3000
  @@ Kirin.logger
  @@ Kirin.router [...]
```

### `Kirin.run`

Run the server inside your own Eio program.

```ocaml
val run :
  ?config:config -> ?stop:unit Eio.Promise.t ->
  sw:Eio.Switch.t -> env:Eio_unix.Stdenv.base -> handler -> unit
```

When `stop` is resolved, no new connection is accepted, running requests get
their responses, and `run` returns.

`Kirin.Server.serve ~env ~socket handler` does the same on a socket that you are
listening on already, for example one on a free port in a test.

### Configuration Types

```ocaml
type config = {
  port : int;             (* Default: 8000 *)
  host : string;          (* Default: "0.0.0.0" *)
  backlog : int;          (* Default: 128 *)
  max_connections : int;  (* Default: 1000; at the limit new clients wait *)
  limits : Limits.t;
}

val default_config : config
```

### Limits

How long a connection waits, in seconds, and how much it takes, in bytes. A time
may be `infinity`.

| Field | Default | |
|---|---|---|
| `idle` | 75 | Until the first byte of the next request. Keep it above the time a load balancer in front keeps its connections. |
| `head` | 10 | From the first byte of a request to the end of its head |
| `head_size` | 65536 | |
| `body` | 20 | Waiting for the body of a request, all waits together |
| `body_rate` | 500 | Every 500 bytes that arrive add a second to `body` |
| `body_size` | 10485760 | A longer body is answered with 413 |
| `handler` | 30 | Until the handler returns its response, without the time it waits for the body; then the answer is 504 |
| `write` | 60 | Until the client has taken the next 64 KiB of a response |
| `unread` | 262144 | What a handler left of a body is read and dropped up to this size |
| `close` | 2 | Reading what a client still sends when the server is done with it |

```ocaml
let limits = { Kirin.Limits.default with body_size = 1_000_000 }
let () = Kirin.start ~limits routes

(* For one route *)
Kirin.post "/video" (fun req ->
  Kirin.Request.set_body_limit 2_000_000_000 req;
  Kirin.Request.set_time_limit 600. req;
  save (Kirin.Request.body_source req))
```

### What happens when something fails

- A handler that raises is answered with 500. The exception goes to the log.
- When the client closes the connection, its handler is cancelled, usually within
  a second. Work that must go on belongs in a switch of the application.
- When a streamed body fails after its first bytes, the connection is cut, so
  that the client sees a failed transfer.

---

## Request

### Request Type

```ocaml
module Request : sig
  type t

  val meth : t -> Http.Method.t
  val path : t -> string            (* percent-encoded, as the client sent it *)
  val uri : t -> Uri.t
  val headers : t -> Http.Header.t
  val peer : t -> Eio.Net.Sockaddr.stream

  (* For tests: a request without a connection *)
  val make :
    ?peer:Eio.Net.Sockaddr.stream -> ?headers:(string * string) list -> ?body:string ->
    Http.Method.t -> string -> t
end
```

```ocaml
let answer = handler (Kirin.Request.make `POST "/users?page=2" ~body:{|{"name":"a"}|})
```

### Path Parameters

```ocaml
(** Get path parameter, raises if not found *)
val param : string -> Request.t -> string

(** Get optional path parameter *)
val param_opt : string -> Request.t -> string option
```

**Example:**
```ocaml
Kirin.get "/users/:id" (fun req ->
  let id = Kirin.param "id" req in
  let name = Kirin.param_opt "name" req in
  (* ... *))
```

### Query Parameters

```ocaml
(** Get the first value of a query parameter, raises if not found *)
val query : string -> Request.t -> string

(** Get the first value of an optional query parameter *)
val query_opt : string -> Request.t -> string option

(** Get every value of a query parameter in the order sent, [] if not found *)
val Kirin.Request.query_all : string -> Request.t -> string list
```

**Example:**
```ocaml
(* GET /search?q=hello&limit=10&tag=a,b&tag=c *)
let q = Kirin.query "q" req         (* "hello" *)
let limit = Kirin.query_opt "limit" req  (* Some "10" *)
let tags = Kirin.Request.query_all "tag" req  (* ["a,b"; "c"] *)
```

### Headers

```ocaml
(** Get header value *)
val header : string -> Request.t -> string option
```

**Example:**
```ocaml
let auth = Kirin.header "Authorization" req
let content_type = Kirin.header "Content-Type" req
```

### Body

```ocaml
(** Get raw body as string *)
val body : Request.t -> string

(** Parse body as JSON: strict RFC 8259, at most 128 levels deep *)
val json_body : Request.t -> (Yojson.Safe.t, Kirin.Json.error) result

(** Parse body as an HTML form: its fields in order, a repeated name once per value *)
val form_body : Request.t -> ((string * string) list, Kirin.Urlencoded.error) result
```

**Example:**
```ocaml
let raw = Kirin.body req

match Kirin.json_body req with
| Ok json -> (* ... *)
| Error e -> Kirin.bad_request ~body:(Kirin.Json.error_message e) ()

match Kirin.form_body req with
| Ok form -> let email = List.assoc_opt "email" form in (* ... *)
| Error e -> Kirin.text ~status:`Request_entity_too_large (Kirin.Urlencoded.error_message e)
```

A long body can be read as it arrives, without keeping it:

```ocaml
Eio.Flow.copy (Kirin.Request.body_source req) file
```

---

## Typed Input

`Kirin.Schema` declares what a handler accepts. The declaration reads JSON, a
form with or without files, or a query string into an OCaml value. Input that
does not fit gives a list of errors with their paths.

```ocaml
type user = { name : string; age : int option; tags : string list }

let user =
  Kirin.Schema.(
    let+ name = field "name" (string ~min_length:1 ~max_length:100 ())
    and+ age = optional_field "age" (int ~minimum:0 ())
    and+ tags = field ~default:[] "tags" (list (string ())) in
    { name; age; tags })

(* A JSON body *)
let create = Kirin.validated (Kirin.Schema.obj user) (fun user _req ->
  Kirin.text ("hello " ^ user.name))

(* The same fields from an HTML form *)
let create_from_form = Kirin.validated_form user (fun user _req ->
  Kirin.redirect ("/users/" ^ user.name))

(* A query string: /users?page=2 *)
let page = Kirin.Schema.(field ~default:1 "page" (int ~minimum:1 ()))
let list_users = Kirin.validated_query page (fun page _req ->
  Kirin.text (Printf.sprintf "page %d" page))
```

A request that does not fit is answered without the handler:

```json
{"errors": [
  {"path": "name", "message": "is required", "code": "required_field"},
  {"path": "tags.2", "message": "must be a string", "code": "type_error"}
]}
```

### Schemas

| Schema | Accepts | Gives |
|---|---|---|
| `string ?min_length ?max_length ?pattern ?format ()` | text; lengths in characters | `string` |
| `int ?minimum ?maximum ?multiple_of ()` | whole numbers | `int` |
| `float ?minimum ?maximum ?exclusive_minimum ?exclusive_maximum ?multiple_of ()` | finite numbers | `float` |
| `bool` | `true`, `false` | `bool` |
| `enum [ ("draft", Draft); ... ]` | one of the names | its value |
| ``const (`String "v1")`` | exactly this value | `unit` |
| `json` | anything | `Yojson.Safe.t` |
| `file` | a file of a form | `Multipart.file` |
| `list ?min_items ?max_items ?unique_items schema` | an array | `'a list` |
| `nullable schema` | `null` as well | `'a option` |
| `obj ?additional fields` | an object | what the fields build |
| `tagged "type" [ ("circle", fields); ... ]` | an object whose `type` names the case | what that case builds |
| `any_of [ schema; ... ]` | what one of them accepts, the first one first | `'a` |
| `map check schema` | what `check` returns `Ok` for | the checked value |
| `recursive "Tree" (fun tree -> ...)` | a value that contains itself | `'a` |

The formats of `string` are `` `Email ``, `` `Uuid ``, `` `Http_url ``, `` `Date ``
and `` `Date_time ``, as in ``string ~format:`Email ()``. A `pattern` has the
syntax of JavaScript's `u` flag. It is searched anywhere in the text: write `^`
and `$` to describe the whole text. Give a `max_length` with it: matching takes
time in proportion to the length of the text and to the size of the pattern, and
a text that is too long is not matched.

A wrong declaration, such as a broken pattern or a field that is declared
twice, raises `Invalid_argument` when the schema is built. Build schemas when
the program starts.

### Reading

```ocaml
(* Whole requests *)
val Kirin.Input.json  : 'a Schema.t -> Request.t -> ('a, Input.error) result
val Kirin.Input.query : 'a Schema.fields -> Request.t -> ('a, Input.error) result
val Kirin.Input.form  : 'a Schema.fields -> Request.t -> ('a, Input.error) result

(* Values that you have already *)
val Kirin.Schema.decode :
  ?max_errors:int -> 'a t -> Yojson.Safe.t -> ('a, Error.t list) result
val Kirin.Schema.decode_pairs :
  ?max_errors:int -> ?files:(string * Multipart.file) list ->
  'a fields -> (string * string) list -> ('a, Error.t list) result
```

An error is `{ path : string list; code : Schema.Error.code }`, where `code` is a
closed variant such as `Too_long { max_length = 100 }`. `Schema.Error.message` is
the text for people, and `Schema.Error.to_json` the answer above.

A page for people shows the errors itself:

```ocaml
let submit req =
  match Kirin.Input.form user req with
  | Ok user -> Kirin.redirect ("/users/" ^ user.name)
  | Error (Invalid errors) -> Kirin.html ~status:`Bad_request (form_page ~errors)
  | Error error -> Kirin.Input.response error
```

### Forms

`Input.form` takes both kinds of form that browsers send, and answers 415 for
any other Content-Type. The schema of a field says how its text is read. `int`
takes decimal digits, `float` also a fraction and an exponent. `bool` takes
`true`, `1`, `yes`, `on` and `false`, `0`, `no`, `off`. `list` takes an item for
each time that the name is there; with any other schema a repeated name is an
error. Objects and `json` take JSON text, also when a script sends it as a
`Blob`.

A browser sends an empty text for an input that nobody filled in. So the empty
text counts as missing for an `optional_field` and for a field with a default.
With `nullable` it is the `null`, so a page that changes a record can tell what
to leave alone from what to clear:

```ocaml
(* None: not sent. Some None: emptied. Some (Some date): a new date. *)
let due = Kirin.Schema.(optional_field "due" (nullable (string ~format:`Date ())))
```

A form with files is in memory as a whole:

```ocaml
let album =
  Kirin.Schema.(
    let+ title = field "title" (string ~min_length:1 ())
    and+ photos = field "photos" (list ~min_items:1 ~max_items:10 file) in
    { title; photos })

let create_album = Kirin.validated_form album (fun album _req -> ...)

(* Of up to 50 MB, instead of the 10 MiB that the server allows by default *)
let create_large_album req =
  Kirin.Request.set_body_limit 50_000_000 req;
  create_album req
```

### JSON Schema

`Kirin.Schema.json_schema schema` is the declaration as JSON Schema 2020-12, the
dialect of OpenAPI 3.1. `Kirin.Openapi` writes OpenAPI 3.0.3 documents and has
schemas of its own.

---

## Response

### Response Type

```ocaml
module Response : sig
  type body =
    | String of string
    | Stream of { length : int option; write : (string -> unit) -> unit }
    | Upgrade of (Eio.Flow.two_way_ty Eio.Resource.t -> unit)

  type t = {
    status : Http.Status.t;
    headers : Http.Header.t;
    body : body;
  }
end
```

The server writes Content-Length, Transfer-Encoding, Connection and Date.

### Basic Responses

```ocaml
(** Plain text response *)
val text : ?status:Http.Status.t -> string -> Response.t

(** HTML response *)
val html : ?status:Http.Status.t -> ?doctype:bool -> string -> Response.t

(** JSON response from Yojson.Safe.t *)
val json : ?status:Http.Status.t -> Yojson.Safe.t -> Response.t

(** JSON response from string *)
val json_string : ?status:Http.Status.t -> string -> Response.t

(** Empty response with status *)
val empty : Http.Status.t -> Response.t
```

**Examples:**
```ocaml
Kirin.text "Hello, World!"
Kirin.html "<h1>Welcome</h1>"
Kirin.html ~doctype:true "<html>...</html>"
Kirin.json (`Assoc [("status", `String "ok")])
Kirin.json_string {|{"ready": true}|}
Kirin.empty `No_content
```

### Streams and Downloads

```ocaml
(** A body that the function sends while it makes it *)
val stream :
  ?status:Http.Status.t -> ?headers:(string * string) list -> ?length:int ->
  ((string -> unit) -> unit) -> Response.t

(** Makes browsers save the body as a file with this name *)
val attachment : string -> Response.t -> Response.t
```

`send` returns when the client has taken the text, so a body may be longer than
the memory. The function is cancelled when the client goes away.

```ocaml
let export db _req =
  Kirin.stream ~headers:[ "Content-Type", "text/csv; charset=utf-8" ] (fun send ->
    send "day,orders\n";
    Orders.iter db (fun order -> send (Orders.to_csv order)))
  |> Kirin.attachment "주문.csv"
```

`Response.stream_flow` is the same for code that writes to a sink of Eio. In the
other direction, `Eio.Flow.copy (Request.body_source req) file` writes a request
body to a file while it arrives. [`examples/streaming`](../examples/streaming/main.ml)
does both.

### Error Responses

```ocaml
(** 404 Not Found *)
val not_found : ?body:string -> unit -> Response.t

(** 400 Bad Request *)
val bad_request : ?body:string -> unit -> Response.t

(** 500 Internal Server Error *)
val server_error : ?body:string -> unit -> Response.t
```

### Redirects

```ocaml
(** Redirect (302 Found) *)
val redirect : ?status:Http.Status.t -> string -> Response.t

(** Permanent redirect (301 Moved Permanently) *)
val redirect_permanent : string -> Response.t
```

**Example:**
```ocaml
Kirin.redirect "/dashboard"
Kirin.redirect ~status:`See_other "/login"
Kirin.redirect_permanent "/new-url"
```

### Response Modifiers

```ocaml
(** Add header to response *)
val with_header : string -> string -> Response.t -> Response.t

(** Set response status *)
val with_status : Http.Status.t -> Response.t -> Response.t
```

**Example:**
```ocaml
Kirin.json data
|> Kirin.with_header "X-Request-ID" "abc123"
|> Kirin.with_status `Created
```

### HTMX Support

```ocaml
(** HTMX-specific response with swap headers *)
val htmx : ?status:Http.Status.t -> ?target:string -> ?swap:string -> string -> Response.t
```

**Example:**
```ocaml
Kirin.htmx ~target:"#content" ~swap:"innerHTML" "<p>Updated!</p>"
(* Sets HX-Retarget and HX-Reswap headers *)
```

### Response Inspection

```ocaml
(** Get response body *)
val response_body : Response.t -> string

(** Get response status code *)
val response_status : Response.t -> int

(** Get response header *)
val response_header : string -> Response.t -> string option
```

---

## Router

### Route Constructors

```ocaml
val get : string -> handler -> route
val post : string -> handler -> route
val put : string -> handler -> route
val patch : string -> handler -> route
val delete : string -> handler -> route
val head : string -> handler -> route
val options : string -> handler -> route
```

### Router

```ocaml
(** Create router from routes *)
val router : route list -> handler

(** Dispatch request to routes *)
val dispatch : route list -> Request.t -> Response.t
```

### Scoped Routes

```ocaml
(** Create scoped routes with prefix and middlewares *)
val scope : string -> middleware list -> route list -> route list
```

**Example:**
```ocaml
let api_routes = Kirin.scope "/api/v1" [auth_middleware; json_middleware] [
  Kirin.get "/users" list_users;
  Kirin.get "/users/:id" get_user;
  Kirin.post "/users" create_user;
]

let routes = Kirin.router (
  [Kirin.get "/" home] @ api_routes
)
```

### Route Patterns

| Pattern | Example | Matches |
|---------|---------|---------|
| Static | `/users` | Exact match |
| Param | `/users/:id` | `/users/123`, `/users/abc` |
| Multi-param | `/users/:id/posts/:pid` | `/users/1/posts/5` |
| Wildcard | `/files/*` | `/files/any/path/here` |

---

## Middleware

### Built-in Middleware

```ocaml
(** Logger - logs requests and responses *)
val logger : middleware

(** Timing - adds X-Response-Time header *)
val timing : middleware

(** CORS - Cross-Origin Resource Sharing *)
val cors : ?config:cors_config -> unit -> middleware

(** Error catcher *)
val catch : (exn -> Request.t -> Response.t) -> middleware

(** Compose middlewares into pipeline *)
val pipeline : middleware list -> middleware
```

### CORS Configuration

```ocaml
type cors_config = {
  origins : string list;      (* Allowed origins, ["*"] for any *)
  methods : string list;      (* Allowed HTTP methods *)
  headers : string list;      (* Allowed headers *)
  credentials : bool;         (* Allow credentials *)
  max_age : int option;       (* Preflight cache duration *)
}

val default_cors_config : cors_config
```

**Example:**
```ocaml
let cors_config = {
  Kirin.default_cors_config with
  origins = ["https://example.com"];
  credentials = true;
}

let () = Kirin.start ~port:8000
  @@ Kirin.cors ~config:cors_config ()
  @@ routes
```

### Custom Middleware

```ocaml
let my_middleware : Kirin.middleware = fun handler req ->
  (* Before handler *)
  let resp = handler req in
  (* After handler *)
  resp
```

**Example - Authentication:**
```ocaml
let auth_required : Kirin.middleware = fun handler req ->
  match Kirin.header "Authorization" req with
  | Some token when verify_token token -> handler req
  | _ -> Kirin.Response.make ~status:`Unauthorized "Unauthorized"
```

**Example - Request Logging:**
```ocaml
let log_requests : Kirin.middleware = fun handler req ->
  let start = Unix.gettimeofday () in
  let resp = handler req in
  let elapsed = Unix.gettimeofday () -. start in
  Printf.eprintf "%s %s %.3fms\n"
    (Http.Method.to_string (Request.meth req))
    (Request.path req)
    (elapsed *. 1000.0);
  resp
```

---

## Static Files

```ocaml
(** Answers for the files of a directory, and leaves the rest to the next handler *)
val static : Static.t -> middleware

(** A handler for one file *)
val file : ?content_type:string -> string -> Request.t -> Response.t
```

### Files of a Release

```ocaml
(** The files in a directory and below it, for the URLs below [at] *)
val Static.load_exn :
  ?types:Media_type.table -> ?cache:(string -> Cache_control.t) -> ?for_one_user:bool ->
  ?hidden:string list -> ?memory:int -> at:string -> string -> Static.t

(** The URL of a file, for its name *)
val Static.url : Static.t -> string -> string
```

```ocaml
let assets = Kirin.Static.load_exn ~at:"/assets" "public"
let style = Kirin.Static.url assets "app.css"   (* "/assets/app.3f2a9c1d.css" *)

let () =
  Kirin.start @@ Kirin.static assets @@ Kirin.compress @@ Kirin.etag @@ routes
```

`load_exn` reads, hashes and compresses the files once, so call it before the server
starts. `load` returns a `result` instead, with the path and the reason. `url` raises
`Invalid_argument` for a file that is not there. Computed when the program starts, as
here, a misspelled name stops the start.

| Request | Answer |
|---|---|
| `/assets/app.3f2a9c1d.css` | The file, for a year: `public, max-age=31536000, immutable` |
| `/assets/app.css` | The file, and browsers ask each time whether it is still the same: `no-cache` |
| `/assets/docs/` | `docs/index.html` |
| `/assets/docs` | A redirect to `/assets/docs/` |
| `/assets/missing.css`, `/assets/.env`, `POST /assets/app.css` | What the next handler says |
| `/assets/app.00000000.css` | The same, with `no-store` if it has no policy of its own |

Every file has a media type, `X-Content-Type-Options: nosniff`, an ETag and
`Accept-Ranges`. Text also has a gzip form for the clients that take it. A client that
has the file gets a 304, and one that asks for a part gets a 206.

| Argument | |
|---|---|
| `~cache` | The policy for the URL without the hash, for the name of a file (default: `no_cache`) |
| `~for_one_user` | `true` when not everybody may see the files, see [below](#files-for-some-users) |
| `~types` | [Media types](#media-types) |
| `~hidden` | Names that are shown although they start with a dot, such as `[ ".well-known" ]` |
| `~memory` | How many bytes stay in memory (default: 64 MiB): the gzip forms first, then the texts, then the other files, and of each the small ones first. What does not fit is read from the disk while it is sent, and the log says so. |

Some build tools put a hash into the names themselves. Browsers may keep those files
for a year too. A page such as `index.html` can never have this policy: it keeps its
name when it changes.

```ocaml
let cache name =
  if String.starts_with ~prefix:"assets/" name then Kirin.Cache_control.immutable
  else Kirin.Cache_control.no_cache

let files = Kirin.Static.load_exn ~cache ~at:"/" "dist"
```

**During a deployment** a page of the old release can ask a new server for a file
that has another hash there. That is a 404. To avoid it, copy the files of the last
release into the new directory under the names that they had in their URLs, such as
`app.3f2a9c1d.css`. `Static.urls` lists them, and the hash is the first 8 digits of
`sha256sum app.css`. A page that names the files changes with them, so
`Static.version` belongs into its tag: see [Conditional Requests](#conditional-requests).

### Files for Some Users

```ocaml
let papers = Kirin.Static.load_exn ~for_one_user:true ~at:"/members" "members"

let members =
  Kirin.scope "/members" [ only_members ]
    [ Kirin.get "/*" (Kirin.Static.middleware papers (fun _ -> Kirin.not_found ())) ]
```

`~for_one_user:true` makes every policy private, so that only browsers keep the files.
Without it a CDN keeps a file for a year after the first member has asked for it, and
gives it to everybody who has the URL.

### An Application in One Page

```ocaml
(** A handler that answers with this file, whatever the path is *)
val Static.page : Static.t -> string -> Request.t -> Response.t
```

```ocaml
let files = Kirin.Static.load_exn ~at:"/" "dist"

let () =
  Kirin.start @@ Kirin.static files
  @@ Kirin.router
       [
         Kirin.get "/api/users" users;
         Kirin.get "/*" (Kirin.Static.page files "index.html");
       ]
```

The page has its tag, its gzip form and its policy. `page` raises `Invalid_argument`
when there is no such file.

A path that ends like the name of a file is a 404 with `no-store`, for example
`/assets/app.3f2a9c1d.js` of the last release. With the page as the answer a browser
would take HTML for a script, and a CDN would keep it under this name. A path of the
application can look like that too, such as `/files/report.pdf`. It gets the page when
the browser asks for `text/html`, as browsers do when somebody opens it.

### Files That Change

```ocaml
val Static.live :
  ?types:Media_type.table -> ?cache:(string -> Cache_control.t) ->
  ?hidden:string list -> at:string -> string -> Static.t
```

`live` looks at the disk for each request: in development, and for files that users
upload. `url` returns the name without a hash, so the same pages work with both.

A page or an SVG that a user uploads can run scripts, and they may do what every page
of its host may do. So show uploads on a host of their own, or as downloads:

```ocaml
let uploads = Kirin.Static.live ~at:"/uploads" "/var/lib/app/uploads"

let download req =
  Kirin.Static.middleware uploads (fun _ -> Kirin.not_found ()) req
  |> Kirin.attachment "upload"
```

### One File

```ocaml
Kirin.get "/robots.txt" (Kirin.file "public/robots.txt")

Kirin.get "/report" (fun req ->
  Kirin.file "/srv/report.pdf" req |> Kirin.attachment "보고서.pdf")
```

The path is up to the program. For names from a client there is `Static.live`.

### Media Types

One table says what the ending of a name means, and what gzip makes smaller:

```ocaml
let types =
  Kirin.Media_type.(
    default
    |> add ~ext:".gpx" "application/gpx+xml"
    |> add ~ext:".glb" "model/gltf-binary")

let assets = Kirin.Static.load_exn ~types ~at:"/assets" "public"
```

---

## Cookies

A cookie is declared once, when the program starts. The declaration sets, reads
and deletes it.

### Declaring

```ocaml
val Cookie.make :
  ?domain:string -> ?path:string -> ?max_age:int -> ?secure:bool ->
  ?http_only:bool -> ?same_site:[ `Strict | `Lax | `None ] -> string -> Cookie.t
```

| Option | Default | Meaning |
|---|---|---|
| `domain` | the host that sets it | also send it to the subdomains of this domain |
| `path` | `/` | send it for this path and below only |
| `max_age` | until the browser closes | keep it for this many seconds |
| `secure` | `true` | HTTPS only. `~secure:false` is for development over plain HTTP |
| `http_only` | `true` | hide it from JavaScript |
| `same_site` | `` `Lax `` | when to send it with requests that other sites trigger |

`make` raises `Invalid_argument` for a declaration that no browser would honour,
such as a `__Host-` name with a domain.

A browser tells cookies apart by name, domain and path. When a release changes
the domain or the path of a declaration, browsers keep the cookie of before and
send both. Give the cookie a new name as well, or delete it with the old
declaration too, wherever the new one is set or deleted:

```ocaml
let old_theme = Kirin.Cookie.make "theme"
let theme = Kirin.Cookie.make ~domain:"example.com" "theme"

let dark_handler _req =
  Kirin.redirect "/" |> Kirin.delete_cookie old_theme |> Kirin.set_cookie theme "dark"
```

### Reading, Setting and Deleting

```ocaml
(** The value, if the request carries the cookie. When it carries the name more
    than once, this is the first one. Which one a browser sends first is not
    defined *)
val cookie : Cookie.t -> Request.t -> string option

(** Name and value of every cookie in the request *)
val cookies : Request.t -> (string * string) list

(** Any string is allowed as a value and comes back unchanged *)
val set_cookie : Cookie.t -> string -> Response.t -> Response.t

(** Make the browser forget the cookie *)
val delete_cookie : Cookie.t -> Response.t -> Response.t
```

**Example:**
```ocaml
let theme = Kirin.Cookie.make ~max_age:(365 * 24 * 3600) "theme"

let dark_handler _req = Kirin.redirect "/" |> Kirin.set_cookie theme "dark"
let reset_handler _req = Kirin.redirect "/" |> Kirin.delete_cookie theme

let home_handler req =
  match Kirin.cookie theme req with
  | Some "dark" -> Kirin.html dark_page
  | Some _ | None -> Kirin.html light_page
```

### Signed Cookies

The client can read a signed cookie but not change it. The signature
(HMAC-SHA256) covers the name, the time the value was set, how long it is valid,
and the value.

```ocaml
(** The key signs. Cookies signed with a previous one are still accepted *)
val Cookie.Signed.key : ?previous:string list -> string -> Cookie.Signed.key

(** The server accepts a value for [valid_for] seconds after it was set. The
    options are those of [Cookie.make] *)
val Cookie.Signed.make :
  ?domain:string -> ?path:string -> ?max_age:int -> ?secure:bool ->
  ?http_only:bool -> ?same_site:[ `Strict | `Lax | `None ] ->
  key:Cookie.Signed.key -> valid_for:int -> string -> Cookie.Signed.t

val cookie_signed :
  ?clock:_ Eio.Time.clock -> Cookie.Signed.t -> Request.t ->
  (string, [ `Missing | `Invalid | `Expired ]) result

val set_cookie_signed :
  ?clock:_ Eio.Time.clock -> Cookie.Signed.t -> string -> Response.t -> Response.t

val delete_cookie_signed : Cookie.Signed.t -> Response.t -> Response.t
```

**Example:**
```ocaml
let login =
  let key = Kirin.Cookie.Signed.key (Sys.getenv "COOKIE_KEY") in
  Kirin.Cookie.Signed.make ~key ~valid_for:3600 "__Host-login"

let login_handler req =
  let user_id = authenticate req in
  Kirin.redirect "/" |> Kirin.set_cookie_signed login user_id

let logout_handler _req =
  Kirin.redirect "/" |> Kirin.delete_cookie_signed login

let protected_handler req =
  match Kirin.cookie_signed login req with
  | Ok user_id -> serve_content user_id
  | Error (`Missing | `Invalid | `Expired) -> Kirin.redirect "/login"
```

- `valid_for` ends the value on the server. `max_age` is how long the browser
  keeps the cookie; without it, the browser forgets it when it closes.
- When a release changes `valid_for`, the shorter time counts for the values that
  browsers hold already.
- A key is random and at least 32 bytes long: `openssl rand -hex 32` prints one.
  Whoever knows it can sign any value, so keep it out of the source code.
- Use the key for nothing but cookies. `Kirin_auth.Csrf` needs a secret of its
  own: its tokens sign text that the client chose, which can be made to look like
  a cookie.
- Replacing a key takes three releases. Then nobody is logged out, not even while
  servers of two releases run side by side:
  1. Add the new key to `~previous`.
  2. Sign with the new key, and put the old one into `~previous`.
  3. Drop the old key, once the values that it signed are no longer valid.
- When the request carries the name more than once, the valid value that was set
  last is taken. A planted cookie without a valid signature does not hide the real
  one, but somebody who has an account can plant their own cookie from another
  subdomain. A name that starts with `__Host-` prevents it: browsers accept such a
  cookie from this host only.
- The clocks of the servers may differ by five minutes. A value from a server
  whose clock was further ahead is `` `Expired ``.
- The value is not encrypted.
- A logout deletes the cookie in the browser. A copy that someone else made
  works until it expires. To end a login everywhere, keep it on the server, for
  example with `Kirin_auth.Session`.

---

## Passwords

`Kirin_auth.Password` (library `kirin.auth`) stores passwords as
PBKDF2-HMAC-SHA256 hashes (RFC 8018).

```ocaml
(** A text to store: $pbkdf2-sha256$i=600000,l=32$salt$hash *)
val hash : pool:Eio.Executor_pool.t -> ?iterations:int -> string -> string

(** [verify ~pool password stored] *)
val verify :
  pool:Eio.Executor_pool.t -> string -> string ->
  (bool, [ `Malformed_hash | `Too_many_iterations of int ]) result

(** Whether a stored hash is out of date *)
val needs_rehash : ?iterations:int -> string -> bool
```

A hash is slow to compute on purpose. `hash` and `verify` compute on a pool of
other domains, so the server goes on with its other requests. Create one pool
when the app starts. `Kirin.start` starts Eio itself and gives the app nothing to
make a pool with, so an app with passwords starts Eio and serves with
`Kirin.run`, which serves from one domain:

```ocaml
let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let pool =
    Eio.Executor_pool.create ~sw ~domain_count:2 (Eio.Stdenv.domain_mgr env)
  in
  Kirin.run ~sw ~env (routes ~pool)
```

To serve from several domains, as `Kirin.start` does, run `Kirin.Server.serve` in
each of them on one socket. `Logger.start` and `set_fs` keep log output and file
access from blocking a domain; `Kirin.start` calls them too:

```ocaml
let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  Kirin.Logger.start sw;
  Kirin.Fs_compat.set_fs (Eio.Stdenv.fs env);
  let domains = Eio.Stdenv.domain_mgr env in
  let handler = routes ~pool:(Eio.Executor_pool.create ~sw ~domain_count:2 domains) in
  let socket =
    Eio.Net.listen ~sw ~backlog:128 ~reuse_addr:true (Eio.Stdenv.net env)
      (`Tcp (Eio.Net.Ipaddr.V4.any, 8000))
  in
  let serve () = Kirin.Server.serve ~env ~socket handler in
  let elsewhere () = Eio.Domain_manager.run domains serve in
  Eio.Fiber.all [ serve; elsewhere; elsewhere; elsewhere ]
```

A job on the pool must not call `hash` or `verify` with the same pool. It would
wait for a free worker while it keeps one busy.

`needs_rehash` is `true` for a hash that Kirin stored before 3.0 and for one with
fewer iterations than the default. A login is the only time when the password is
known, so replace such a hash there:

```ocaml
let log_in ~pool user password =
  match Password.verify ~pool password user.password_hash with
  | Ok true ->
    if Password.needs_rehash user.password_hash then
      save_password_hash user (Password.hash ~pool password);
    welcome user
  | Ok false -> wrong_password ()
  | Error (`Malformed_hash | `Too_many_iterations _) -> ask_for_a_new_password user
```

---

## Templates

A template is parsed once, when the program starts, and rendered for every
request.

### Parsing

```ocaml
type template = Template.t

(** The template, or the first mistake in the text *)
val template_parse : string -> (template, Template.error) result

(** The same for a template in the program text. Raises [Invalid_argument] *)
val template_parse_exn : string -> template
```

```ocaml
(* In Kirin.Template *)
type error = { line : int; column : int; reason : reason }

type reason =
  | Unterminated_tag
  | Unterminated_comment
  | Tag_in_comment
  | Invisible_character of Uchar.t  (* such as the no-break space U+00A0 *)
  | Unknown_tag of string
  | Section_without_end of string
  | End_without_section of string
  | Wrong_end of { expected : string; found : string }
  | Else_without_section
  | Second_else of string

val error_to_string : error -> string
```

**Example:**
```ocaml
let () =
  match Kirin.template_parse "{{#if admin}}<a href=/admin>Admin</a>" with
  | Ok _ -> ()
  | Error e -> prerr_endline (Kirin.Template.error_to_string e)
  (* line 1, column 1: {{#if admin}} has no {{/if admin}} *)
```

### Context

```ocaml
(** Template context type *)
type template_context = Yojson.Safe.t

(** Empty context *)
val template_context_empty : template_context

(** Create context from string pairs *)
val template_context : (string * string) list -> template_context

(** Create context with various types *)
val template_context_of : (string * Yojson.Safe.t) list -> template_context
```

### Rendering

```ocaml
(* In Kirin.Template: the template for {{> name}}. None prints nothing *)
type partials = string -> t option
```

```ocaml
(** Render template with context *)
val template_render : ?partials:Template.partials -> template_context -> template -> string

(** Render template to HTML response *)
val template_html : ?partials:Template.partials -> template_context -> template -> Response.t

(** Replace {{name}} in plain text; no parsing and no escaping *)
val template_interpolate : string -> (string * string) list -> string

(** HTML escape string *)
val html_escape : string -> string
```

`template_interpolate` reads the text once and never looks into the values. A
placeholder without a value stays as it is.

Partials nest at most 32 deep and expand at most 100,000 times per render. An
include past a limit prints nothing and logs one warning.

### Template Syntax

| Syntax | Description |
|--------|-------------|
| `{{var}}` | HTML-escaped interpolation |
| `{{{var}}}` | Raw interpolation (no escaping) |
| `{{#if key}}...{{else}}...{{/if key}}` | Conditional |
| `{{#unless key}}...{{else}}...{{/unless key}}` | Inverted conditional |
| `{{#each key}}...{{else}}...{{/each key}}` | Iteration; `{{else}}` is for a list without items |
| `{{user.name}}` | Dot notation |
| `{{! comment }}` | Comment (ignored) |
| `{{!-- comment --}}` | The same, for a comment with tags in it |
| `{{> partial}}` | Partial include |

- `{{else}}` can be left out, and so can the key in an end tag: `{{/if}}`. Both
  belong to the innermost open section.
- Spaces and line breaks inside the braces do not matter.
- Every other text between two braces is a mistake that `template_parse`
  reports. To show two braces on a page, take them from a value: values are
  never searched for tags.
- A key has letters, digits, `_`, `-`, `$`, `:`, `?` and non-ASCII characters
  other than spaces.
- A key that is not in the context prints nothing and counts as false. Also
  false are `null`, `false`, `0`, `""` and `[]`.
- Numbers print as in JSON, without an exponent: `10.0` prints `10`.

### Iteration Variables

Inside `{{#each}}` blocks:
- `{{this}}` - Current item, and `{{this.name}}` a field of it
- `{{@index}}` - Current index (0-based)
- `{{@first}}` - True if first item
- `{{@last}}` - True if last item

Other names are looked up in the item, then in the items around it, then in the
context. `{{this.name}}` looks only in the item, so write it for a field that an
item may lack: on a page with a `description`, `{{description}}` prints that one
for an item without its own. For the same reason, a partial that includes itself
for the children of an item needs `{{#each this.children}}`.

**Example:**
```ocaml
let page = Kirin.template_parse_exn {|
<ul>
{{#each users}}
  <li class="{{#if @first}}first{{/if}}">
    <a href="{{base}}/{{id}}">{{name}}</a> ({{email}})
  </li>
{{else}}
  <li>Nobody yet</li>
{{/each}}
</ul>
|}

let handler _req =
  Kirin.template_html
    (Kirin.template_context_of [
       ("base", `String "/users");
       ("users", `List [
         `Assoc [("id", `Int 1); ("name", `String "Alice"); ("email", `String "alice@example.com")];
         `Assoc [("id", `Int 2); ("name", `String "Bob"); ("email", `String "bob@example.com")];
       ]);
     ])
    page
```

---

## Internationalization

### Catalogue

A catalogue holds the texts of all languages. It is built when the program
starts and does not change: every function returns a new one. All requests can
read it at the same time.

```ocaml
(* In Kirin.I18n *)
type t
type locale = string  (* a language tag: "ko", "en-US" *)
type key = string

val create : ?default_locale:locale -> unit -> t
val add_translations : locale -> (key * string) list -> t -> t

(** The texts of [fallback] stand in for those that [locale] does not have.
    Adds [locale] to the available ones. Raises [Invalid_argument] if that
    would make a cycle *)
val set_fallback : locale:locale -> fallback:locale -> t -> t

val available_locales : t -> locale list
val has_locale : locale -> t -> bool
```

A locale name that is not a language tag, such as `ko_KR` or `english`, raises
`Invalid_argument`.

### Translation

```ocaml
val translate :
  t -> locale:locale -> ?args:(string * string) list -> ?count:int -> key -> string

type translator = key -> ?args:(string * string) list -> ?count:int -> unit -> string

val translator : t -> locale:locale -> translator

(** For the value of the Accept-Language header *)
val translator_for_header : t -> string option -> translator
```

A text is looked up in the locale, then in its fallbacks, then in the default
locale. If it is nowhere, the answer is the key.

`translate` takes the locale as it is: `ko-KR` does not find the texts of `ko`.
A tag that comes from elsewhere, such as the settings of a user, has to go
through `detect_locale` first: `I18n.detect_locale catalogue "ko-KR"` is `ko`.

Each `{{name}}` in a text is replaced by the value of `name` in `~args`. Values
are plain text: they are not searched for placeholders, and not HTML-escaped. In
a page, print a translation with `{{name}}` in a template or with
`Kirin.html_escape`.

A `{{` that belongs to no placeholder, as in `Hello {{name}`, is a mistake of
the author. `add_translations` and `add_plural` raise `Invalid_argument` for it,
and a file with it does not load. The same goes for a no-break space between the
braces, which word processors put there. Other braces are plain text: `{name}`,
`}}`. To show two opening braces, take them from a value.

**Example:**
```ocaml
module I18n = Kirin.I18n

let catalogue =
  I18n.create ()
  |> I18n.add_translations "en" [ ("greeting", "Hello, {{name}}!") ]
  |> I18n.add_translations "ko" [ ("greeting", "안녕하세요, {{name}}님!") ]

let handler req =
  let t = I18n.translator_for_header catalogue (Kirin.header "accept-language" req) in
  Kirin.text (t "greeting" ~args:[ ("name", "Mina") ] ())
  (* So that a cache does not give it to readers of other languages. *)
  |> Kirin.with_header "vary" "Accept-Language"
```

### Plural Forms

```ocaml
type plural_category = Zero | One | Two | Few | Many | Other

(** A text that depends on a number *)
val add_plural :
  locale -> key:key ->
  ?zero:string -> ?one:string -> ?two:string -> ?few:string -> ?many:string ->
  other:string -> t -> t

(** The form for a number; None for a language without a rule *)
val plural_category : locale -> int -> plural_category option
```

`~count` picks the form by the rule of the language that the text is written in,
and is the value of `{{count}}`. A `count` in `~args` replaces that value, for
example by a formatted number. `other` stands in for a form that is left out,
and is used when there is no `~count`.

```ocaml
let cart =
  I18n.create ()
  |> I18n.add_plural "en" ~key:"items" ~one:"{{count}} item" ~other:"{{count}} items"
  |> I18n.add_plural "ko" ~key:"items" ~other:"상품 {{count}}개"

let cart_line locale count = I18n.translate cart ~locale ~count "items"
```

`add_plural` raises `Invalid_argument` for a language that is not in this table.
The rules are those of CLDR 48, which has them for 217 languages:

| Languages | Forms |
|---|---|
| bm bo dz hnj id ig ii ja jbo jv kde kea km ko lkt lo ms my nqo osa sah ses sg su th to tpi vi wo yo yue zh | other |
| af an asa ast az bal bem bez bg brx ce cgg chr ckb da de dv ee el en eo et eu fi fo fur fy gl gsw ha haw hu ia ie io jgo jmc ka kaj kcg kk kkj kl ks ksb ku ky lb lg lij mas mgo ml mn mr nah nb nd ne nl nn nnh no nr ny nyn om or os pap ps rm rof rwk saq sc sd sdh seh sn so sq ss ssy st sv sw syr ta te teo tig tk tn tr ts ug ur uz ve vo vun wae xh xog yi | one (1), other |
| ak am as bho bn csw doi fa ff gu guw hi hy kab kn kok ln mg nso pa pcm si ti wa zu | one (0-1), other |
| ceb fil | one (0-3, 5, 7-8, ...), other |
| is mk | one (1, 21, 31, ...), other |
| tzm | one (0-1, 11-99), other |
| he iu naq sat se sma smi smj smn sms | one (1), two (2), other |
| ca es it lld pt-PT scn vec | one (1), many (whole millions), other |
| blo cv ksh lag | zero (0), one (1), other |
| be ru uk | one (1, 21, 31, ...), few (2-4, 22-24, 32-34, ...), many (0, 5-20, 25-30, ...) |
| bs hr sr | one (1, 21, 31, ...), few (2-4, 22-24, 32-34, ...), other |
| cs sk | one (1), few (2-4), other |
| fr pt | one (0-1), many (whole millions), other |
| lv prg | zero (0, 10-20, 30, ...), one (1, 21, 31, ...), other |
| lt | one (1, 21, 31, ...), few (2-9, 22-29, 32-39, ...), other |
| pl | one (1), few (2-4, 22-24, 32-34, ...), many (0, 5-21, 25-31, ...) |
| ro | one (1), few (0, 2-19, 101-119, ...), other |
| shi | one (0-1), few (2-10), other |
| dsb hsb sl | one (1, 101, 201, ...), two (2, 102, 202, ...), few (3-4, 103-104, 203-204, ...), other |
| gd | one (1, 11), two (2, 12), few (3-10, 13-19), other |
| gv | one (1, 11, 21, ...), two (2, 12, 22, ...), few (0, 20, 40, ...), other |
| sgs | one (1, 21, 31, ...), two (2), few (3-9, 22-29, 32-39, ...), other |
| br | one (1, 21, 31, ...), two (2, 22, 32, ...), few (3-4, 9, 23-24, ...), many (whole millions), other |
| ga | one (1), two (2), few (3-6), many (7-10), other |
| mt | one (1), two (2), few (0, 3-10, 103-110, ...), many (11-19, 111-119, 211-219, ...), other |
| ar ars | zero (0), one (1), two (2), few (3-10, 103-110, 203-210, ...), many (11-99, 111-199, 211-299, ...), other |
| cy | zero (0), one (1), two (2), few (3), many (6), other |
| kw | zero (0), one (1), two (2, 22, 42, ..., and some whole thousands), few (3, 23, 43, ...), many (21, 41, 61, ...), other |

A count is a whole number. The forms that a language has for fractions only are
not in the table and are never chosen: `many` in cs, gv, lt, sgs and sk, and
`other` in be, pl, ru and uk. A text needs `other` in every language, because it
is also the text without a `~count`.

Use the codes `he`, `id` and `fil`, not their old names `iw`, `in` and `tl`.

### Translation Files

One JSON file per locale, such as `locales/en.json` and `locales/pt-BR.json`:

```json
{
  "title": "Shop",
  "nav": { "home": "Home", "cart": "Cart" },
  "items": { "one": "{{count}} item", "other": "{{count}} items" }
}
```

This file has the keys `title`, `nav.home`, `nav.cart` and `items`. An object
with no other names than `zero`, `one`, `two`, `few`, `many` and `other` holds
the plural forms of one text. Every other object is a group.

A name that is none of these next to `other` and another one, as in
`{"one": ..., "other": ..., "=0": ...}`, is an error. A misspelt `other` is not:
`{"one": ..., "othr": ...}` is a group.

```ocaml
val load_directory : path:string -> t -> (t, load_error) result
val load_json : locale:locale -> path:string -> t -> (t, load_error) result

(** The first mistake *)
type load_error = { path : string; problem : problem }

type problem =
  | Unreadable of string
  | Not_a_language_tag of string
  | Not_json of string
  | Not_an_object
  | Not_a_text of key
  | Unclosed_placeholder of key
  | Invisible_character of { key : key; character : Uchar.t }
  | Duplicate_key of key
  | Plural_without_other of key
  | Not_a_plural_form of key
  | No_plural_rule of key
  | No_translation_file  (* nothing in the directory ends in .json *)

val load_error_to_string : load_error -> string
```

**Example:**
```ocaml
let texts () =
  match I18n.load_directory ~path:"locales" (I18n.create ()) with
  | Ok catalogue -> catalogue
  | Error error -> failwith (I18n.load_error_to_string error)
  (* locales/ko.json: "items" has plural forms, but not "other" *)
```

### The Locale of a Request

```ocaml
(** The locale for an Accept-Language header, or the default locale *)
val detect_locale : t -> string -> locale

(** The languages of the header, the preferred ones first *)
val parse_accept_language : string -> locale list
```

`detect_locale` is the lookup of RFC 4647, section 3.4. The languages in the
header are tried by their weight, and each is shortened from the end until there
is a locale with this name.

| Header | Locales | Answer | Why |
|---|---|---|---|
| `ko-KR` | `en`, `ko` | `ko` | shortened |
| `pt-PT` | `en`, `pt-BR` | `en` | no other region |
| `pt` | `en`, `pt-BR` | `pt-BR` | a language stands for its variants |
| `zh-TW, zh;q=0.9` | `en`, `zh-Hans`, `zh-Hant` | `zh-Hant` | the script of Taiwan |
| `zh-HK` | `en`, `zh-CN`, `zh-TW` | `zh-TW` | another region with the same script |
| `zh-TW` | `en`, `zh-CN` | `en` | another region, another script |
| `en;q=0.5, ko;q=0.9` | `en`, `ko` | `ko` | weight |
| `fr, ko;q=0` | `en`, `ko` | `en` | `q=0` refuses |

`en` is the default locale here. `*` and malformed parts of the header are
ignored. Name a locale after the language alone (`ko`), unless there are several
variants of it: a request for `ko-US` finds `ko`, but not `ko-KR`.

Some languages are written in several scripts. For Chinese, Serbian, Uzbek,
Punjabi and 28 others, the script that is usual in the region (likelySubtags of
CLDR 48) counts as a part of the name: `zh-TW` means `zh-Hant-TW`, and `zh` means
`zh-Hans`. A locale in the other script is the answer only if there is none in
the right one: `zh-TW` finds `zh` only without `zh-Hant`, `zh-HK` and the like.
If the header also has the language with a region or a script, the preferred one
of these tells the script of the language alone: in `zh, zh-HK;q=0.9`, `zh` means
`zh-Hant`.

Every response that depends on the header needs `Vary`, or a cache may give it
to readers of other languages. This page also needs the locale itself, for
`<html lang>`:

```ocaml
let page req =
  let header = Option.value (Kirin.header "accept-language" req) ~default:"" in
  let locale = I18n.detect_locale catalogue header in
  let t = I18n.translator catalogue ~locale in
  Kirin.html
    (Printf.sprintf "<html lang=%S><p>%s</p></html>" locale
       (Kirin.html_escape (t "greeting" ~args:[ ("name", "Mina") ] ())))
  |> Kirin.with_header "vary" "Accept-Language"
```

A page with a tag of its own has the locale in the tag, and `Vary` in `~headers`: see
[Conditional Requests](#conditional-requests).

### Numbers, Money and Dates

```ocaml
val format_number : ?locale:locale -> float -> string

(** [currency] is an ISO 4217 code, such as "EUR", in any case *)
val format_currency : ?locale:locale -> currency:string -> float -> string

val format_date : ?locale:locale -> year:int -> month:int -> day:int -> unit -> string
```

The formats are those of CLDR 48, except for the date of `en`:

| Locale | Number | EUR | Date |
|---|---|---|---|
| `en-US` | 1,234.5 | €1,234.50 | 01/05/2024 |
| `en` | 1,234.5 | €1,234.50 | 2024-01-05 |
| `ko` | 1,234.5 | €1,234.50 | 2024년 1월 5일 |
| `ja`, `zh` | 1,234.5 | €1,234.50 | 2024年1月5日 |
| `th` | 1,234.5 | €1,234.50 | 05/01/2567 |
| `de` | 1.234,5 | 1.234,50 € | 05.01.2024 |
| `es`, `it` | 1234,5 | 1234,50 € | 05/01/2024 |
| `pt` | 1.234,5 | € 1.234,50 | 05/01/2024 |
| `nl` | 1.234,5 | € 1.234,50 | 05-01-2024 |
| `vi` | 1.234,5 | 1.234,50 € | 05/01/2024 |
| `fr` | 1 234,5 | 1 234,50 € | 05/01/2024 |
| `ru` | 1 234,5 | 1 234,50 € | 05.01.2024 |
| `uk` | 1 234,5 | 1 234,50 EUR | 05.01.2024 |
| `pl` | 1234,5 | 1234,50 € | 05.01.2024 |
| `cs`, `sk` | 1 234,5 | 1 234,50 € | 05. 01. 2024 |
| `ar` | 1,234.5 | 1,234.50 € | 05/01/2024 |
| all others | 1234.5 | 1234.50 EUR | 2024-01-05 |

A language has its format alone and with its main region (`es-ES`, `pt-BR`,
`zh-CN`, `zh-Hans`; `ar` only alone). Other regions, such as `en-GB` and `es-MX`,
are among "all others", because they write the same digits with another meaning.

CLDR writes dates in `en` as in `en-US`. kirin does not, because `en` is also the
answer of `detect_locale` for a British reader of a site with one English
translation, who would read 01/05/2024 as the first of May.

- `es`, `it` and `pl` group digits from five digits on: `12.345,6`.
- Spaces are no-break spaces (U+00A0, in French numbers U+202F). Arabic texts
  contain direction marks.
- Amounts are rounded to the digits that the currency has in CLDR 48: two after
  the point for most, none for 46 currencies such as JPY, KRW and HUF, three for
  BHD, JOD, KWD, LYD, OMR and TND, four for CLF and UYW. A five rounds away from
  zero.
- USD, EUR, GBP, CNY, JPY and KRW have a symbol. Other currencies show their
  code: `1234,50 PLN` in Polish.

---

## WebSocket

`Kirin.Websocket`. The interface file has the details.

### Handshake

```ocaml
type t
type message = Text of string | Binary of string

(** Which web pages may connect. *)
type origins = [ `Same_host | `Only of string list | `Any ]

(** The response that turns the connection into a WebSocket connection, and then
    calls the function with it. A request that does not ask for one gets a 426,
    a malformed one a 400, a page that may not connect a 403. *)
val upgrade :
  ?origins:origins ->         (* `Same_host *)
  ?protocols:string list ->   (* the preferred one first *)
  ?max_message:int ->         (* 1 MiB; a longer message ends the connection *)
  ?ping_every:float ->        (* 30 seconds *)
  Request.t -> (t -> unit) -> Response.t

(** The subprotocol that both sides speak. *)
val protocol : t -> string option
```

### Messages

```ocaml
(** The next message; [None] is the end of the connection. *)
val receive : t -> message option

(** Calls the function with each message until the connection ends. *)
val iter : (message -> unit) -> t -> unit

(** Returns when the operating system has taken the message.
    Raises [Closed] after the end of the connection. When it is cancelled, the
    client gets the whole message or nothing of it. *)
val send : t -> message -> unit
exception Closed of t

val close : ?code:int -> ?reason:string -> t -> unit
```

A function that returns closes the connection with the code 1000. One that
raises closes it with 1011, and the log gets the exception; `Closed` of its own
connection counts as a normal end. When the server stops, clients get the code
1001 and the function has `limits.handler` seconds to finish.

A connection belongs to the domain that serves it. In another one, `send`,
`receive` and `close` raise `Invalid_argument`.

### Limits

| What | Limit |
|---|---|
| A message | `max_message`; the code 1009 |
| Messages that wait for `receive` | about `max_message` bytes, then the server stops reading |
| A client that sends nothing | gone after one to two times `ping_every` |
| A client that takes nothing | `limits.write` seconds for 64 KiB |
| Open connections | count in `max_connections` |

---

## Hub

`Kirin.Hub` passes messages on to everybody who follows. The interface file has
the details.

```ocaml
type 'a t

(** Keeps the last [keep] messages: that is how far a subscriber can be behind. *)
val create : ?keep:int -> unit -> 'a t   (* 1000 *)

(** Never waits. From any domain. *)
val publish : 'a t -> 'a -> unit

(** Subscribers get what was published before, and then [Closed]. *)
val close : 'a t -> unit

(** What is published from now on, and before that the last [recent] messages. *)
val subscribe : ?recent:int -> 'a t -> 'a subscription   (* 0 *)

type 'a news = Message of 'a | Missed of int | Closed

val next : 'a subscription -> 'a news          (* waits *)
val poll : 'a subscription -> 'a news option   (* does not *)

(** What a subscriber has seen, as text for a client to keep, and the way back
    from there. [None]: the hub no longer has everything since then. *)
val position : 'a subscription -> string
val resume : 'a t -> string -> 'a subscription option
```

A subscription is a position in the messages that the hub keeps. It holds
nothing, so there is no function to end it.

A chat room:

```ocaml
let room : string Kirin.Hub.t = Kirin.Hub.create ()

let chat req =
  Kirin.Websocket.upgrade req (fun ws ->
    let messages = Kirin.Hub.subscribe ~recent:50 room in
    let rec pass_on () =
      match Kirin.Hub.next messages with
      | Message text -> Kirin.Websocket.send ws (Text text); pass_on ()
      | Missed _ -> Kirin.Websocket.close ~code:1008 ~reason:"too slow" ws
      | Closed -> ()
    in
    Eio.Fiber.first pass_on (fun () ->
      Kirin.Websocket.iter
        (function Text text -> Kirin.Hub.publish room text | Binary _ -> ())
        ws))
```

A hub reaches the subscribers of one process.

---

## Server-Sent Events

`Kirin.Sse`. The interface file has the details.

### Events

```ocaml
val data : string -> event                (* arrives as a "message" event *)
val event : string -> string -> event     (* the name, the data *)
val with_id : string -> event -> event
val with_retry : int -> event -> event    (* milliseconds *)
val encode : event -> string
```

### Responses

```ocaml
(** A response for the events that the function sends. It ends when the function
    returns. *)
val stream : ?heartbeat:float -> ((event -> unit) -> unit) -> Response.t

(** Passes on what is published in a hub. *)
val follow :
  ?heartbeat:float ->                  (* 15 seconds *)
  ?recent:int ->                       (* see [Hub.subscribe] *)
  snapshot:(unit -> event list) ->     (* how things are *)
  event:('a -> event option) ->        (* what changes; [None]: not for this client *)
  'a Hub.t -> Request.t -> Response.t

(** What a client that comes back has got last. [follow] looks at it itself. *)
val last_event_id : Request.t -> string option
```

| A client of `follow` that | gets |
|---|---|
| is new | the snapshot, then each message from then on |
| comes back | what it has missed, then each message from then on |
| has missed more than the hub keeps, or reads too slowly | the snapshot again |
| has got everything from a hub that was closed | 204: a browser does not ask again |

A quiet stream sends a line that browsers ignore every `heartbeat` seconds.
Proxies close connections that are quiet, and without a try nobody finds out that
a client is gone.

Every open stream counts in `max_connections`.

---

## Multipart Forms

Forms that can have files: requests whose Content-Type is `multipart/form-data`.
To declare what such a form contains, see [Typed Input](#typed-input).

### In Memory

```ocaml
type file = { filename : string; content_type : string option; content : string }
type t = { fields : (string * string) list; files : (string * file) list }

val Kirin.Multipart.read :
  ?limits:limits -> Request.t -> (t, Kirin.Multipart.error) result
```

**Example:**
```ocaml
let upload_handler req =
  match Kirin.Multipart.read req with
  | Error error ->
    Kirin.text ~status:(Kirin.Multipart.status error) (Kirin.Multipart.error_message error)
  | Ok { fields; files } ->
    let title = Option.value (List.assoc_opt "title" fields) ~default:"" in
    Kirin.json (`Assoc [
      ("title", `String title);
      ("files", `List (List.map (fun (_, (file : Kirin.Multipart.file)) ->
        `Assoc [("name", `String file.filename); ("bytes", `Int (String.length file.content))]) files));
    ])
```

**HTML Form:**
```html
<form action="/upload" method="POST" enctype="multipart/form-data">
  <input type="text" name="title">
  <input type="file" name="document">
  <button type="submit">Upload</button>
</form>
```

A file input that the user left empty is not in `files`. A name that the form
repeats is in the list once for each. The body is kept, so a middleware and the
handler can both read the form.

### Part by Part

```ocaml
type part = {
  name : string;
  filename : string option;  (* None for a field that is not a file *)
  content_type : string option;
  body : Eio.Flow.source_ty Eio.Resource.t;
}

val Kirin.Multipart.iter :
  ?limits:limits -> Request.t -> (part -> unit) -> (unit, Kirin.Multipart.error) result
```

The function gets each part while it arrives, so a file need not fit into
memory:

```ocaml
let upload dir req =
  let saved = ref [] in
  let save (part : Kirin.Multipart.part) =
    if Option.is_some part.filename then
      let path = Eio.Path.(dir / Kirin.Secure_random.random_hex 16) in
      Eio.Path.with_open_out ~create:(`Exclusive 0o600) path (fun file ->
          saved := path :: !saved;
          Eio.Flow.copy part.body file)
  in
  let delete_all () = Eio.Cancel.protect (fun () -> List.iter Eio.Path.unlink !saved) in
  match Kirin.Multipart.iter req save with
  | Ok () -> Kirin.empty `No_content
  | Error error ->
    delete_all ();
    Kirin.text ~status:(Kirin.Multipart.status error) (Kirin.Multipart.error_message error)
  | exception exn ->
    let backtrace = Printexc.get_raw_backtrace () in
    delete_all ();
    Printexc.raise_with_backtrace exn backtrace
```

An upload can break off after the function has read a part of it. Then
`Eio.Flow.copy` raises `Kirin.Multipart.Failed`, and `iter` returns the error. When
the client closes the connection, or the time of the handler is over, the handler
is cancelled, and `iter` ends with that exception. The example deletes the files in
both cases, also those that had arrived.

### Limits and Errors

```ocaml
type limits = {
  max_parts : int;         (* 1000 *)
  max_header_bytes : int;  (* 16 KiB for the header lines of one part *)
  max_field_bytes : int;   (* 1 MiB for one field that is not a file *)
}

Kirin.Multipart.(iter ~limits:{ default_limits with max_parts = 5000 } req save)
```

The whole form may be as long as any other body: 10 MiB, unless `Kirin.start` gets
other `limits`. A handler that takes more says so before it reads:

```ocaml
Kirin.Request.set_body_limit 1_000_000_000 req
```

| Error | Status |
|---|---|
| `Not_multipart` | 415 |
| `Too_many_parts _`, `Header_too_large _`, `Field_too_large _` | 413 |
| `Bad_boundary`, `Malformed_part` | 400 |
| `Cut_off`: the form ends before its closing delimiter | 400 |
| `Unreadable (Too_large _)`: the body is longer than it may be | 413 |
| `Unreadable Timed_out`: the client stopped sending | 408 |
| `Unreadable (Cut_short \| Bad_chunk)`: the body did not arrive as a whole | 400 |

### Names

Field names, file names and content types are what the client says. A file name
has no control characters and no directories: `../../etc/passwd` is `passwd`.
Still store a file under a name of your own, because two clients can send the
same one.

---

## Caching

[`examples/site`](../examples/site/main.ml) uses all of this in one program.

### Cache-Control

```ocaml
(** A policy for a group of routes *)
val cache_control : Cache_control.t -> middleware

module Cache_control : sig
  val no_store : t                (* nobody keeps it *)
  val no_cache : t                (* everybody may, and asks before each use *)
  val private_no_cache : t        (* the same, for the browser of one user *)
  val private_ : ?stale_while_revalidate:int -> int -> t
  val public : ?s_maxage:int -> ?stale_while_revalidate:int -> int -> t
  val immutable : t               (* for a year, for a URL that never shows anything else *)
  val for_one_user : t -> t       (* no cache between the server and the browser *)
end
```

```ocaml
Kirin.scope "/posts"
  [ Kirin.cache_control (Kirin.Cache_control.public ~s_maxage:600 60) ]
  [ Kirin.get "/:id" show_post ]
```

The policy goes to answers to GET and HEAD that have no Cache-Control of their own:

- An answer that succeeds, and a 304, get it. If the answer sets a cookie, it is for
  one user, so a public policy becomes a private one.
- An error, 400 and above, gets `no-store`. Otherwise a CDN could show a 404 after
  the page is there.
- A redirect stays as it is.

It looks at the answers of the handlers behind it. So a middleware that sets a cookie
goes behind it too, or sets a `Cache-Control` of its own.

### Conditional Requests

```ocaml
(** Compares pages that are ready with what the client has *)
val etag : middleware

(** Names the version of a page *)
val with_etag : Etag.t -> Response.t -> Response.t

(** Decides before the page is made *)
val Conditional.respond :
  ?etag:Etag.t -> ?last_modified:float -> ?headers:(string * string) list ->
  Request.t -> (unit -> Response.t) -> Response.t
```

`Kirin.etag` gives each 200 the hash of its body as an ETag, unless the handler has
set one. A client that has this version gets a 304 without a body, and one that asks
for a part gets a 206. The handler runs each time, so this saves the way and not the
work. Streams pass through.

A handler that knows the version of what it shows saves the work too:

```ocaml
(* When the program starts. The layout is in the program, and the page names the files. *)
let release =
  Digest.to_hex (Digest.file Sys.executable_name) ^ Kirin.Static.version assets

let show db req =
  let post = Posts.find db (Kirin.param "id" req) in
  let accepted = Option.value (Kirin.header "accept-language" req) ~default:"" in
  let locale = Kirin.I18n.detect_locale catalogue accepted in
  Kirin.Conditional.respond req
    ~etag:(Kirin.Etag.weak [ string_of_int post.revision; release; locale ])
    ~headers:[ "Vary", "Accept-Language" ]
    (fun () -> Kirin.html (page ~locale post))
```

**The tag names everything that the page is made of.** What it leaves out stays old
for those who have the page, and a reload does not help them:

- the revision of what the page shows, and for a list the ones of all its entries,
- the release, because the layout and the names of the style sheets change with it,
- the user, when the page says who is logged in, or shows what this user may do,
- the language, when there is more than one.

**`~headers` has what the 304 has to say too.** A cache takes over what a 304 says
about how long and for whom it may keep the page: `Cache-Control`, `Expires`, `Vary`
and `Content-Location`. When the function returns one of them that is not in
`~headers`, the page goes out without its tag, and the log says once which one it is.
What `Kirin.cache_control` adds to a group of routes is no problem, because it sees the
304 as well.

`Etag.weak` says that two pages have the same meaning. `Etag.strong` promises the same
bytes. `If-Match` works with a strong one only, and so does a download that goes on
where it broke off.

With PUT, PATCH and DELETE the function runs only if the client named the current
version with `If-Match`, or no version at all. Otherwise the answer is a 412, and the
change of somebody else is not lost:

```ocaml
let update db req =
  let document = Documents.find db (Kirin.param "id" req) in
  Kirin.Conditional.respond req ~etag:(Kirin.Etag.strong document.version) (fun () ->
    Documents.store db document (Kirin.body req);
    Kirin.empty `No_content)
```

Between `find` and `store` somebody else can be faster still. Do both in one
transaction.

### Values in Memory

```ocaml
module Cache : sig
  type ('k, 'v) t

  (* [clock] is for tests *)
  val create :
    ?clock:_ Eio.Time.Mono.t -> ?max_size:int -> ?default_ttl:float -> unit -> ('k, 'v) t
  val get_or_set : ?ttl:float -> ('k, 'v) t -> 'k -> (unit -> 'v) -> 'v

  (* Keeps an Ok, and no Error *)
  val get_or_set_result :
    ?ttl:float -> ('k, ('v, 'e) result) t -> 'k ->
    (unit -> ('v, 'e) result) -> ('v, 'e) result

  val get : ('k, 'v) t -> 'k -> 'v option
  val set : ?ttl:float -> ('k, 'v) t -> 'k -> 'v -> unit
  val remove : ('k, 'v) t -> 'k -> bool
  val remove_if : ('k, 'v) t -> ('k -> 'v -> bool) -> unit
  val clear : ('k, 'v) t -> unit
  val stats : ('k, 'v) t -> stats
end
```

```ocaml
(* Up to 10,000 users, for five minutes *)
let users = Kirin.Cache.create ~max_size:10_000 ~default_ttl:300. ()

let get_user db id =
  Kirin.Cache.get_or_set_result users id (fun () -> Users.find db id)

let rename_user db id name =
  let renamed = Users.rename db id name in
  ignore (Kirin.Cache.remove users id : bool);
  renamed
```

- Of all requests that need the same user at the same time, one asks the database.
  The others wait for its result.
- `get_or_set_result` is for functions that return a `result`, as the ones of `Db` do.
  When the database is away, everybody who waits gets the `Error`, and the next request
  asks again. `get_or_set` keeps whatever its function returns, so an `Error` would stay
  for five minutes here. When a function raises, both keep nothing.
- When the cache is full, the entry goes that was not used for the longest time.
- `remove` goes after the change. A `get_or_set` that read the old user just before
  does not put it back.
- Keys are compared by what they contain, so a tuple is a key too. The key has to name
  everything that the value depends on, such as the user or the language.
- A cache works in every domain and before the server starts.

---

## Compression

```ocaml
(** gzip for the clients that take it *)
val compress : ?min_size:int -> middleware
```

```ocaml
let () =
  Kirin.start @@ Kirin.static assets @@ Kirin.compress @@ Kirin.etag @@ routes
```

It compresses text of 1 KiB and more (`~min_size`). Photos, sound, video and archives
are compressed already and stay as they are. So do streams, bodies that have a
Content-Encoding, and responses with `Cache-Control: no-transform`.

The ETag of a compressed page ends in `-gzip`, because its bytes are others. A handler
does not see that: it finds its own tag in `If-None-Match`. So `compress` goes around
`etag`. The files of `Kirin.static` have their gzip form already, so they stay outside.

`Compress.middleware ~pool` compresses bodies of more than 64 KiB on another domain.
Without a pool it does so in steps, and other requests go on in between.
`Compress.gzip` compresses a string.

A page that shows a secret, such as a key, and also text from the request should not be
compressed. It gets shorter when that text is the beginning of the secret, so its length
gives the secret away letter by letter (an attack called BREACH). Send such a page with a
`Cache-Control` like `private, no-cache, no-transform`.

---

## Rate Limiting

### Configuration

```ocaml
type rate_limit_config = {
  requests_per_second : float;
  burst_size : int;
}

val default_rate_limit_config : rate_limit_config
(* { requests_per_second = 10.0; burst_size = 20 } *)
```

### Middleware

```ocaml
(** Rate limiting middleware *)
val rate_limit : ?config:rate_limit_config -> ?get_key:(Request.t -> string) -> middleware
```

**Parameters:**
- `?config` - Rate limit configuration
- `?get_key` - Function to extract client identifier (default: `Ratelimit.get_client_id`, the connection's peer IP address). Behind `n` proxies that append to `X-Forwarded-For`, pass `~get_key:(Kirin.Ratelimit.get_client_id ~proxy_hops:n)`

**Example:**
```ocaml
let strict_limit = {
  Kirin.requests_per_second = 1.0;
  burst_size = 5;
}

let () = Kirin.start ~port:8000
  @@ Kirin.rate_limit ~config:strict_limit
  @@ routes
```

**Response Headers:**
- `X-RateLimit-Limit` - Maximum requests
- `X-RateLimit-Remaining` - Remaining requests
- `X-RateLimit-Reset` - Seconds until reset
- `Retry-After` - Seconds to wait (on 429)

---

## Internal Modules

For advanced use cases, internal modules are exposed:

```ocaml
module Request = Request
module Response = Response
module Router = Router
module Middleware = Middleware
module Static = Static
module Media_type = Media_type
module Cookie = Cookie
module Etag = Etag
module Conditional = Conditional
module Cache_control = Cache_control
module Multipart = Multipart
module Compress = Compress
module Ratelimit = Ratelimit
module Websocket = Websocket
module Sse = Sse
module Template = Template
```

**Example:**
```ocaml
(* Direct access to internal functions *)
let content_type = Kirin.Media_type.(of_name default) "file.json"
let etag = Kirin.Etag.generate "content"
```

---

## Database

`Kirin.Db` runs statements on PostgreSQL and SQLite through
[Caqti](https://github.com/paurkedal/ocaml-caqti).

kirin links no database driver. Add the one you need to your executable and to
your opam file:

```dune
(executable
 (name main)
 (libraries kirin caqti-driver-postgresql)) ; or caqti-driver-sqlite3
```

### Connect

Connect once, when the program starts, and pass the database to the handlers:

```ocaml
let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  match Kirin.Db.connect ~sw ~env "postgresql://app@db.internal/shop" with
  | Error error -> failwith (Kirin.Db.error_to_string error)
  | Ok db ->
    migrate db;
    Kirin.run ~sw ~env (Kirin.router [ Kirin.get "/users/:id" (user db) ])
```

`connect` opens one connection, so a wrong address or password shows at the
start. Further connections are opened when requests need them, and all are closed
when `sw` ends. Every domain may use the database.

Special characters in the user name and the password have to be percent-encoded.
`connect` refuses an address in which a part of the password would be read as a
host, a port or a path.

| Field of `Db.config` | Default | Meaning |
|---|---|---|
| `max_size` | 10 | The most connections open at one time |
| `idle_timeout` | 300 s | A connection that nobody used for this long is closed |
| `max_age` | 1800 s | A connection that was opened this long ago is closed when nobody uses it |
| `acquire_timeout` | 10 s | How long a request waits for a free connection |
| `connect_timeout` | 5 s | How long the server may take to accept a connection |
| `statement_timeout` | 15 s | How long one statement may run |
| `prepared_statements` | `true` | Set it to `false` behind PgBouncer in transaction mode |

Without prepared statements kirin does not tell the server about
`statement_timeout`. Set it on the role instead:
`ALTER ROLE app SET statement_timeout = '15s'`.

PostgreSQL's client library blocks the domain in which it connects. So kirin
opens and closes these connections in a domain of its own, and the server goes on
answering while the database is down. When a connection cannot be opened, all
requests that wait at that moment get the error.

SQLite gets one connection that stays open, so `"sqlite3::memory:"` keeps its
data until `sw` ends. `statement_timeout` is then the time a statement waits for
another process that has locked the file. SQLite checks foreign keys only after
`PRAGMA foreign_keys = ON`, which you send with `Db.use` after `connect`.

### Statements

A request is an SQL text with the types of its parameters and of its rows.
Define it once, outside of the handler:

```ocaml
let user_name =
  Kirin.Db.find_opt_req Kirin.Db.Type.int Kirin.Db.Type.string
    "SELECT name FROM users WHERE id = ?"

let unavailable error =
  Kirin.Logger.error "%s" (Kirin.Db.error_to_string error);
  Kirin.Response.make ~status:`Service_unavailable
    (`String (Kirin.Db.public_message error))

let show_user db id =
  match Kirin.Db.use db (fun (module C) -> C.find_opt user_name id) with
  | Ok (Some name) -> Kirin.text name
  | Ok None -> Kirin.not_found ()
  | Error error -> unavailable error

let user db req =
  match int_of_string_opt (Kirin.param "id" req) with
  | Some id -> show_user db id
  | None -> Kirin.not_found ()
```

`error_to_string` names the host and the statement and belongs in the log.
`public_message` is one fixed sentence for each kind of error and may go into a
response.

`Caqti_error.cause` says which constraint a statement has violated:

```ocaml
let insert_user =
  Kirin.Db.Infix.(Kirin.Db.Type.(string ->. unit)) "INSERT INTO users (name) VALUES (?)"

let register db name =
  match Kirin.Db.use db (fun (module C) -> C.exec insert_user name) with
  | Ok () -> Kirin.text "Welcome"
  | Error ((`Request_failed _ | `Response_failed _) as error)
    when Caqti_error.cause error = `Unique_violation ->
    Kirin.Response.make ~status:`Conflict (`String "This name is taken")
  | Error error -> unavailable error
```

A request holds one statement. Several of them, and statements such as `BEGIN`
and `COMMIT`, are an error, and nothing is sent.

A statement that was sent runs to its end, also when the request is cancelled.
The cancellation takes effect before the next statement.

### Transactions

```ocaml
(* Takes the amount only if it is there. *)
let withdraw =
  Kirin.Db.(find_opt_req Type.(t3 int int int) Type.int)
    "UPDATE accounts SET balance = balance - ? WHERE id = ? AND balance >= ? RETURNING id"

let deposit =
  Kirin.Db.Infix.(Kirin.Db.Type.(t2 int int ->. unit))
    "UPDATE accounts SET balance = balance + ? WHERE id = ?"

let transfer db ~from ~into amount =
  Kirin.Db.transaction db (fun (module C) ->
    match C.find_opt withdraw (amount, from, amount) with
    | Error error -> Error error
    | Ok None -> Error `Not_enough_money
    | Ok (Some _) -> C.exec deposit (amount, into))

let pay db ~from ~into amount =
  match transfer db ~from ~into amount with
  | Ok () -> Kirin.text "Paid"
  | Error `Not_enough_money ->
    Kirin.Response.make ~status:`Conflict (`String "Not enough money")
  | Error (#Kirin.Db.error as error) -> unavailable error
```

`Ok` commits. An `Error`, an exception and a cancellation roll back. The function
may return errors of its own, here `` `Not_enough_money ``, next to the ones of
`Db.error`, which `#Kirin.Db.error` stands for in a pattern.

`~isolation:Kirin.Db.Serializable` sets the isolation level on PostgreSQL. SQLite
runs every transaction like that. PostgreSQL may refuse such a transaction
because of another one, and the app has to run it again. `Kirin_postgresql` in the
library `kirin.postgresql` tells these errors from others:

```ocaml
let rec serializable ?(attempts = 3) db f =
  match Kirin.Db.transaction db ~isolation:Kirin.Db.Serializable f with
  | Error error
    when attempts > 1
         && List.mem (Kirin_postgresql.sqlstate error) [ Some "40001"; Some "40P01" ] ->
    serializable ~attempts:(attempts - 1) db f
  | result -> result
```

### Migrations

`Kirin.Migrate` makes each change to the schema once, in the order of the
versions, and records it in the table `_kirin_migrations`:

```ocaml
let migrations =
  Kirin.Migrate.[
    migration ~version:1 ~name:"create_users"
      ~up:"CREATE TABLE users (id INTEGER PRIMARY KEY, name TEXT NOT NULL);
           CREATE INDEX users_by_name ON users (name);"
      ~down:"DROP TABLE users";
    migration ~version:2 ~name:"add_email"
      ~up:"ALTER TABLE users ADD COLUMN email TEXT"
      ~down:"ALTER TABLE users DROP COLUMN email";
  ]

let migrate db =
  match Kirin.Migrate.up db migrations with
  | Ok versions -> Kirin.Logger.info "%d migrations applied" (List.length versions)
  | Error { error = Newer_version version; _ } ->
    Kirin.Logger.warn "The database is at version %d already" version
  | Error failure -> failwith (Kirin.Migrate.failure_to_string failure)
```

Call it after `Db.connect` and before `Kirin.run`.

- A script and its record are one transaction. A script that fails leaves nothing
  behind, and the next `up` starts with it again.
- Several instances of an app may start at the same time. One of them migrates,
  and the others wait and then find the work done.
- Do not change a script that was applied somewhere, not even its indentation:
  `up` then returns `Changed_script`. Add another migration instead.
- An instance of the old release can start after the new one has migrated. It gets
  `Newer_version` and can go on, as above, if the change left it what it needs.
  So a release adds what it needs, and removes only what the release before it
  does not use any more.
- `Unknown_version` means that the list and the database have different
  histories. Give a new migration a version above all others, or the old release
  gets this error too.
- A database that has its tables already is taken over with
  `Migrate.mark_applied db ~up_to:3 migrations`. Do this once and by hand.
- A script cannot contain `BEGIN` or `COMMIT`, and on SQLite neither `VACUUM` nor
  `PRAGMA foreign_keys`, which do not work in a transaction. The error says what
  to do instead.
- Behind PgBouncer in transaction mode, migrate over a connection to the server
  itself. A `SET` in a script would otherwise reach other clients.
- `Migrate.down db migrations (Last 1)` rolls the last migration back;
  `Down_to version` and `All` go further. `Migrate.status` lists every version.
- PostgreSQL refuses a few statements in a transaction, such as
  `CREATE INDEX CONCURRENTLY`. For them there is `without_transaction`:

```ocaml
let index_email =
  Kirin.Migrate.(
    without_transaction
      (migration ~version:3 ~name:"index_email"
         ~up:"DROP INDEX CONCURRENTLY IF EXISTS users_by_email;
              CREATE INDEX CONCURRENTLY users_by_email ON users (email)"
         ~down:"DROP INDEX CONCURRENTLY IF EXISTS users_by_email"))
```

If such a script stops halfway, a part of it stays in the database and the next
`up` runs it from the start. The `DROP INDEX` removes the broken index of a build
that failed.

---

## High-Performance Modules

### Pool

A pool of connections that several fibers and domains share. It opens
connections when they are needed, up to a limit, and lends each one to one
caller at a time.

```ocaml
(** A pool of ['conn]. ['err] is what [connect] returns when it fails. *)
type ('conn, 'err) t

type 'err error =
  | Timeout          (** No connection came free within acquire_timeout *)
  | Closed           (** The switch of the pool has ended *)
  | Connect of 'err  (** Opening a connection failed while the caller waited *)

(** Times are seconds *)
val create :
  sw:Eio.Switch.t ->
  clock:_ Eio.Time.Mono.t ->
  ?domain_mgr:_ Eio.Domain_manager.t ->  (** For a connect that blocks its domain *)
  ?min_size:int ->             (** Stay open without a caller (default: 0) *)
  ?max_size:int ->             (** Most connections at one time (default: 10) *)
  ?idle_timeout:float ->       (** Close after this long without a caller (default: 300.0) *)
  ?max_age:float ->            (** Close this long after opening (default: infinity) *)
  ?acquire_timeout:float ->    (** Longest wait for a connection (default: 30.0) *)
  ?check:('conn -> bool) ->    (** Does an idle connection still work? (default: yes) *)
  ?pp_connect_error:(Format.formatter -> 'err -> unit) ->  (** For the log *)
  (sw:Eio.Switch.t -> ('conn, 'err) result) ->
  ('conn, 'err) t

(** Borrow a connection for the length of the call *)
val use :
  ?acquire_timeout:float -> ('conn, 'err) t -> ('conn -> 'a) -> ('a, 'err error) result

(** Connections that are idle, lent and being opened, and callers that wait *)
val stats : ('conn, 'err) t -> stats
```

- The pool lives as long as `sw`. When `sw` ends, idle connections are closed,
  lent ones are closed when they come back, and callers get `Closed`.
- Callers that have to wait are served in the order in which they came.
- When the function given to `use` raises, or its fiber is cancelled, the
  connection is closed: nobody knows where the exchange stopped.
- `connect ~sw` ties the connection to the switch it gets. The pool ends that
  switch to close the connection.
- When a connection cannot be opened, all callers that wait at that moment get the
  error.
- Some C libraries block the domain in which they connect. With `~domain_mgr` the
  pool opens and closes its connections in a domain that it starts for this.

**Example:**
```ocaml
let connect_to net address ~sw =
  match Eio.Net.connect ~sw net address with
  | socket -> Ok socket
  | exception (Eio.Io _ as error) -> Error error

let ask_upstream sockets question =
  Kirin.Pool.use sockets (fun socket ->
    Eio.Flow.copy_string (question ^ "\n") socket;
    Eio.Buf_read.(line (of_flow socket ~max_size:4096)))

(* In the main function of the server *)
let sockets =
  Kirin.Pool.create ~sw ~clock:(Eio.Stdenv.mono_clock env) ~max_size:20
    (connect_to (Eio.Stdenv.net env) (`Tcp (Eio.Net.Ipaddr.V4.loopback, 9000)))
```

---

### Backpressure

Flow control to prevent fast producers from overwhelming slow consumers.

```ocaml
(** Backpressure strategy *)
type strategy =
  | Block        (** Block producer until consumer catches up *)
  | Drop_oldest  (** Drop oldest items when buffer full *)
  | Drop_newest  (** Drop newest items when buffer full *)
  | Error        (** Raise exception when buffer full *)
```

#### Buffer

```ocaml
(** Bounded buffer with backpressure *)
module Buffer : sig
  type 'a t

  val create : ?strategy:strategy -> capacity:int -> unit -> 'a t
  val push : 'a t -> 'a -> bool  (** Returns false if dropped *)
  val pop : 'a t -> 'a option
  val size : 'a t -> int
  val is_full : 'a t -> bool
end
```

#### Channel

```ocaml
(** Async channel with backpressure *)
module Channel : sig
  type 'a t

  val create : ?capacity:int -> unit -> 'a t
  val send : 'a t -> 'a -> unit
  val receive : 'a t -> 'a
  val try_receive : 'a t -> 'a option
  val close : 'a t -> unit
end
```

#### Rate Limiter

```ocaml
(** Token bucket rate limiter *)
module RateLimiter : sig
  type t

  val create : ?rate:float -> ?burst:int -> unit -> t
  val acquire : t -> unit     (** Block until token available *)
  val try_acquire : t -> bool (** Non-blocking, returns false if no token *)
  val acquire_n : t -> int -> unit
end
```

**Example:**
```ocaml
(* Rate-limited API calls *)
let api_limiter = Kirin.Backpressure.RateLimiter.create
  ~rate:10.0  (* 10 requests/second *)
  ~burst:20   (* Allow burst of 20 *)
  ()

let api_handler req =
  if Kirin.Backpressure.RateLimiter.try_acquire api_limiter then
    process_request req
  else
    Kirin.Response.make ~status:`Too_many_requests "Rate limited"

(* Bounded work queue *)
let work_buffer = Kirin.Backpressure.Buffer.create
  ~strategy:Drop_oldest ~capacity:1000 ()

let submit_work item =
  if not (Kirin.Backpressure.Buffer.push work_buffer item) then
    Printf.eprintf "Work dropped due to backpressure\n"
```

---

### Jobs

Background job queue with priority levels and retry support.

```ocaml
(** Job priority *)
type priority =
  | Critical  (** Highest priority *)
  | High
  | Normal
  | Low       (** Lowest priority *)

(** Job status *)
type 'a status =
  | Pending
  | Running
  | Completed of 'a
  | Failed of exn
```

#### Queue Operations

```ocaml
(** Create job queue *)
val create : ?workers:int -> ?max_queue_size:int -> unit -> 'a t

(** Start processing jobs *)
val start : 'a t -> unit

(** Stop processing *)
val stop : 'a t -> unit

(** Submit job *)
val submit : ?priority:priority -> ?max_retries:int -> 'a t -> (unit -> 'a) -> job_id

(** Get job status *)
val status : 'a t -> job_id -> 'a status

(** Wait for job completion *)
val wait : 'a t -> job_id -> 'a status

(** Cancel pending job *)
val cancel : 'a t -> job_id -> bool

(** Queue statistics *)
val stats : 'a t -> stats
```

**Example:**
```ocaml
(* Email sending queue *)
let email_queue = Kirin.Jobs.create ~workers:4 ()
let () = Kirin.Jobs.start email_queue

let send_welcome_email user =
  let job_id = Kirin.Jobs.submit ~priority:High email_queue (fun () ->
    Email.send ~to_:user.email ~subject:"Welcome!" ~body:"..."
  ) in
  Printf.printf "Email job queued: %s\n" job_id

(* Async job with status check *)
let export_handler req =
  let job_id = Kirin.Jobs.submit ~priority:Low export_queue (fun () ->
    generate_large_report ()
  ) in
  Kirin.json (`Assoc [("job_id", `String job_id); ("status", `String "pending")])

let status_handler req =
  let job_id = Kirin.query "id" req in
  match Kirin.Jobs.status export_queue job_id with
  | Completed url -> Kirin.json (`Assoc [("status", `String "done"); ("url", `String url)])
  | Running -> Kirin.json (`Assoc [("status", `String "processing")])
  | Pending -> Kirin.json (`Assoc [("status", `String "queued")])
  | Failed exn -> Kirin.json (`Assoc [("status", `String "failed"); ("error", `String (Printexc.to_string exn))])
```

---

### Parallel

OCaml 5 Domain-based parallel computation for CPU-bound tasks.
True parallelism without GIL limitations.

```ocaml
(** Get recommended domain count based on CPUs *)
val recommended_domains : unit -> int
```

#### Parallel Collections

```ocaml
(** Parallel map *)
val map : ?domains:int -> ('a -> 'b) -> 'a list -> 'b list

(** Parallel iter *)
val iter : ?domains:int -> ('a -> unit) -> 'a list -> unit

(** Parallel filter *)
val filter : ?domains:int -> ('a -> bool) -> 'a list -> 'a list

(** Parallel reduce *)
val reduce : ?domains:int -> ('a -> 'a -> 'a) -> 'a -> 'a list -> 'a

(** Parallel map with index *)
val mapi : ?domains:int -> (int -> 'a -> 'b) -> 'a list -> 'b list
```

#### Fork-Join

```ocaml
(** Run two computations in parallel *)
val both : (unit -> 'a) -> (unit -> 'b) -> 'a * 'b

(** Run three computations in parallel *)
val triple : (unit -> 'a) -> (unit -> 'b) -> (unit -> 'c) -> 'a * 'b * 'c

(** Run all computations in parallel *)
val all : (unit -> 'a) list -> 'a list
```

#### Domain Pool

```ocaml
module Pool : sig
  type t

  val create : ?size:int -> unit -> t
  val map : t -> ('a -> 'b) -> 'a list -> 'b list
  val shutdown : t -> unit
end
```

**Example:**
```ocaml
(* Parallel image processing *)
let process_images images =
  Kirin.Parallel.map ~domains:8 process_single_image images

(* Parallel aggregation *)
let total = Kirin.Parallel.reduce ~domains:4 (+) 0 numbers

(* Fork-join for independent computations *)
let (user_data, order_data) = Kirin.Parallel.both
  (fun () -> fetch_user_data user_id)
  (fun () -> fetch_order_data user_id)

(* Chunked processing for fine-grained work *)
let results = Kirin.Parallel.map_chunked ~chunk_size:100 ~domains:4
  tiny_computation huge_list
```

---

## Performance Tips

### Streaming for Large Data
```ocaml
(* BAD: The whole file is in memory for each request *)
let download _req = Kirin.text (Kirin.Fs_compat.load "huge.csv")

(* GOOD: 64 KiB at a time, and a download that broke off can go on *)
let download = Kirin.file "huge.csv"
```

### Connection Pooling
```ocaml
(* BAD: New connection per request *)
let handler env req =
  Eio.Switch.run @@ fun sw ->
  match Kirin.Db.connect ~sw ~env "postgresql://app@db.internal/shop" with
  | Ok db -> user db req
  | Error error -> unavailable error

(* GOOD: Connect once, and borrow one of the open connections *)
let handler db req = user db req
```

### Caching Hot Data
```ocaml
(* When this expires, one request loads it, and the others wait for that *)
let get_config key =
  Kirin.Cache.get_or_set_result configs key (fun () -> load_config_from_db key)
```

### Parallel for CPU-Bound Work
```ocaml
(* Use Parallel for CPU-intensive operations *)
let results = Kirin.Parallel.map ~domains:8 expensive_computation items

(* Use Jobs for I/O-bound background work *)
Kirin.Jobs.submit queue (fun () -> send_email user)
```

---

## React Integration

The `Kirin_react` module provides three levels of React integration.

### Level 1: Static Serving

Serve Vite build output with SPA fallback.

```ocaml
open Kirin_react

let () =
  let routes = Vite.static_routes () @ [
    Kirin.get "/api/users" api_users;
  ] in
  Kirin.start ~port:3000 @@ Kirin.router routes
```

### Level 2: Hydration

Server HTML shell with `__INITIAL_DATA__` for SEO.

```ocaml
let handler req =
  let user = fetch_current_user req in
  let manifest = Manifest.load "dist/.vite/manifest.json" |> Result.get_ok in
  Kirin_react.hydrate_response
    ~title:"User Profile"
    ~meta:[("og:title", "Profile"); ("description", "User profile page")]
    ~initial_data:(Some (`Assoc [("user", user_to_json user)]))
    ~manifest
    ~entry:"index.html"
    ()
```

### Level 3: Full SSR

Server-side rendering with Node.js worker pool.

```ocaml
let () =
  let config = {
    Ssr.default_config with
    bundle = "dist/server/entry-server.js";
    workers = 4;
    timeout = 5.0;
  } in
  let engine = Kirin_react.create_ssr ~config () in
  at_exit (fun () -> Ssr.shutdown engine);

  let routes = [
    Kirin.get "/api/*" api_handler;
    Kirin.get "/*" (Kirin_react.ssr_handler engine);
  ] in
  Kirin.start ~port:3000 @@ Kirin.router routes
```

### Manifest Module

```ocaml
module Manifest : sig
  type entry = {
    file: string;
    src: string;
    is_entry: bool;
    css: string list;
    assets: string list;
    dynamic_imports: string list;
    imports: string list;
  }
  type t = (string * entry) list

  val load : string -> (t, string) result
  val resolve : t -> string -> string option
  val css_for : t -> string -> string list
  val preload_hints : ?base_url:string -> t -> string -> string
end
```

### Meta Module

```ocaml
module Meta : sig
  val title : string -> string
  val description : string -> string
  val og : name:string -> content:string -> string
  val twitter : name:string -> content:string -> string
  val canonical : string -> string
end
```

### SSR Configuration

```ocaml
type config = {
  bundle: string;           (* Path to Node.js SSR bundle *)
  workers: int;             (* Number of worker processes *)
  timeout: float;           (* Render timeout in seconds *)
  memory_limit_mb: int;     (* Memory limit per worker *)
  restart_after: int;       (* Restart after N requests *)
}

val default_config : config
(* bundle = "dist/server/entry-server.js"
   workers = 4
   timeout = 5.0
   memory_limit_mb = 200
   restart_after = 5000 *)
```

### SSR Statistics

```ocaml
type stats = {
  total_renders: int;
  errors: int;
  timeouts: int;
  avg_time_ms: float;
  cache_size: int;
  cache_hit_rate: float;
  active_workers: int;
  idle_workers: int;
}

val stats : Ssr.t -> stats
```

### Streaming SSR

```ocaml
module Streaming : sig
  module SSE : sig
    val response : engine:Ssr.t -> url:string -> ?props:Yojson.Safe.t -> unit -> Kirin.Response.t
  end
end
```
