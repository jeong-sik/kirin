# Kirin

**The Shameless Copycat: Best Ideas from Dream, Axum, and Next.js—now in OCaml 5.**

Kirin doesn't reinvent the wheel. It steals the best patterns from the industry and implement them on top of **OCaml 5's Direct-style (Eio)**. It's a curated collection of proven web architectures tailored for the multicore era.

- **Dream's API** (DX)
- **Axum's Routing** (Architecture)
- **Next.js's SSR** (Framework integration)
- **Relay's Data-fetching** (Protocol)

```ocaml
let () = Kirin.start ~port:8000
  @@ Kirin.logger
  @@ Kirin.router [
       Kirin.get "/" (fun _ -> Kirin.html "Hello, Kirin!");
       Kirin.get "/hello/:name" (fun req ->
         let name = Kirin.param "name" req in
         Kirin.html ("Hello, " ^ name ^ "!"));
       Kirin.get "/api/users/:id" (fun req ->
         let id = Kirin.param "id" req in
         Kirin.json (`Assoc [("id", `Int (int_of_string id))]));
     ]
```

## Features

### Core Web Framework
- **Direct-style async** - No Lwt monads, just functions
- **Type-safe routing** - Path params with `:name` syntax
- **Typed input** - One declaration reads JSON, forms and query strings into OCaml values
- **Middleware composition** - `@@` operator for chaining
- **Multicore performance** - Built on Eio for performance
- **WebSocket support** - RFC 6455 compliant
- **Server-Sent Events** - Real-time streaming
- **Template engine** - Mustache-like syntax with HTML escaping
- **Cookie handling** - Cookies declared once; signed ones carry their name and an expiry
- **File uploads** - Multipart form-data parsing
- **Static files** - URLs with the hash of the file, gzip, ranges
- **Rate limiting** - Token bucket algorithm
- **Compression** - gzip for the clients that take it
- **Conditional requests** - 304 for what a client has already, 412 for a lost update
- **Cache-Control** - One policy for a group of routes

### Components
- **Streaming** - Downloads and uploads that are never whole in memory
- **Connection Pool** - Lends connections to fibers on every domain, closes idle and broken ones
- **Database** - PostgreSQL and SQLite through Caqti: transactions, time limits, migrations
- **Backpressure** - Flow control to prevent producer overwhelming consumer
- **Cache** - Values in memory with an expiry; requests that need the same one share the work
- **Background Jobs** - Priority job queue with retry support
- **Parallel Processing** - OCaml 5 Domain-based true parallelism

## Installation

```bash
opam pin add kirin git+https://github.com/jeong-sik/kirin.git
```

### Dependencies

- OCaml 5.2+
- eio, eio_main
- http 6.x
- yojson, uri
- digestif (for HMAC/hashing)
- decompress (for gzip)

## Quick Start

Create `main.ml`:

```ocaml
let () = Kirin.start ~port:3000
  @@ Kirin.logger
  @@ Kirin.router [
       Kirin.get "/" (fun _ -> Kirin.html "<h1>Hello!</h1>");
     ]
```

Build and run:

```bash
dune exec ./main.exe
# Server running at http://localhost:3000
```

## Routing

### Basic Routes

```ocaml
Kirin.get "/path" handler      (* GET *)
Kirin.post "/path" handler     (* POST *)
Kirin.put "/path" handler      (* PUT *)
Kirin.patch "/path" handler    (* PATCH *)
Kirin.delete "/path" handler   (* DELETE *)
Kirin.head "/path" handler     (* HEAD *)
Kirin.options "/path" handler  (* OPTIONS *)
```

### Path Parameters

```ocaml
Kirin.get "/users/:id" (fun req ->
  let id = Kirin.param "id" req in
  Kirin.json (`Assoc [("user_id", `String id)]))

Kirin.get "/posts/:user_id/:post_id" (fun req ->
  let user_id = Kirin.param "user_id" req in
  let post_id = Kirin.param "post_id" req in
  (* ... *))
```

### Scoped Routes

```ocaml
let auth_middleware handler req =
  match Kirin.header "Authorization" req with
  | Some _ -> handler req
  | None -> Kirin.Response.make ~status:`Unauthorized "Unauthorized"

let admin_routes = Kirin.scope "/admin" [auth_middleware] [
  Kirin.get "/dashboard" dashboard_handler;
  Kirin.get "/users" users_handler;
  Kirin.post "/users" create_user_handler;
]

let routes = Kirin.router (
  [Kirin.get "/" home_handler] @ admin_routes
)
```

## Request Handling

```ocaml
(* Path parameters *)
let id = Kirin.param "id" req
let name = Kirin.param_opt "name" req  (* Returns option *)

(* Query parameters *)
let page = Kirin.query "page" req
let limit = Kirin.query_opt "limit" req

(* Headers *)
let auth = Kirin.header "Authorization" req

(* Body *)
let body = Kirin.body req                 (* Raw string *)
let json = Kirin.json_body req            (* Result of Yojson.Safe.t *)
let form = Kirin.form_body req            (* Result of (string * string) list *)

(* Cookies: see "Cookies" below for how [theme] and [login] are declared *)
let choice = Kirin.cookie theme req        (* string option *)
let user = Kirin.cookie_signed login req   (* Ok value, or Error with the reason *)
```

## Typed Input

```ocaml
type user = { name : string; age : int option; tags : string list }

let user =
  Kirin.Schema.(
    let+ name = field "name" (string ~min_length:1 ~max_length:100 ())
    and+ age = optional_field "age" (int ~minimum:0 ())
    and+ tags = field ~default:[] "tags" (list (string ())) in
    { name; age; tags })

(* The handler runs only when the body fits. Otherwise the answer is a 400
   with all errors: {"errors":[{"path":"name","message":"is required",...}]} *)
let create = Kirin.validated (Kirin.Schema.obj user) (fun user _req ->
  Kirin.text ("hello " ^ user.name))

let create_from_form = Kirin.validated_form user (fun user _req ->
  Kirin.redirect ("/users/" ^ user.name))
```

`Kirin.validated_query` reads the query string, and `Kirin.Schema.json_schema`
writes the declaration as JSON Schema.

## Response Helpers

```ocaml
(* Basic responses *)
Kirin.html "<h1>Hello</h1>"
Kirin.text "plain text"
Kirin.json (`Assoc [("status", `String "ok")])
Kirin.json_string {|{"already": "serialized"}|}

(* Status codes *)
Kirin.empty `No_content
Kirin.not_found ()
Kirin.bad_request ()
Kirin.server_error ()

(* Redirects *)
Kirin.redirect "/new-url"
Kirin.redirect_permanent "/moved"

(* Modify responses *)
Kirin.html "content"
|> Kirin.with_header "X-Custom" "value"
|> Kirin.with_status `Created

(* Cookies *)
Kirin.html "content"
|> Kirin.set_cookie theme "dark"
|> Kirin.set_cookie_signed login "user-42"

Kirin.redirect "/"
|> Kirin.delete_cookie_signed login

(* HTMX support *)
Kirin.htmx ~target:"#main" ~swap:"innerHTML" "<div>Updated</div>"
```

## Middleware

Middlewares are handler transformers: `handler -> handler`

```ocaml
let () = Kirin.start ~port:8000
  @@ Kirin.logger              (* Log requests/responses *)
  @@ Kirin.timing              (* X-Response-Time header *)
  @@ Kirin.cors ()             (* CORS headers *)
  @@ Kirin.compress            (* gzip *)
  @@ Kirin.etag                (* 304 for a page that the client has already *)
  @@ Kirin.rate_limit          (* Rate limiting *)
  @@ Kirin.catch handler       (* Error handling *)
  @@ routes
```

### Custom Middleware

```ocaml
let auth_middleware : Kirin.middleware = fun handler req ->
  match Kirin.header "Authorization" req with
  | Some token when is_valid token -> handler req
  | _ -> Kirin.Response.make ~status:`Unauthorized "Unauthorized"

let request_id : Kirin.middleware = fun handler req ->
  let resp = handler req in
  Kirin.with_header "X-Request-ID" (generate_id ()) resp
```

### CORS Configuration

```ocaml
let cors_config : Kirin.cors_config = {
  origins = ["https://example.com"; "https://app.example.com"];
  methods = ["GET"; "POST"; "PUT"; "DELETE"];
  headers = ["Content-Type"; "Authorization"];
  credentials = true;
  max_age = Some 86400;
}

let () = Kirin.start ~port:8000
  @@ Kirin.cors ~config:cors_config ()
  @@ routes
```

### Rate Limiting

```ocaml
let rate_config : Kirin.rate_limit_config = {
  requests_per_second = 10.0;
  burst_size = 20;
}

let () = Kirin.start ~port:8000
  @@ Kirin.rate_limit ~config:rate_config
  @@ routes
```

## Static Files

```ocaml
let assets = Kirin.Static.load_exn ~at:"/assets" "public"

let home _req =
  Kirin.html (Printf.sprintf {|<link rel="stylesheet" href="%s">|}
    (Kirin.Static.url assets "app.css"))

let () = Kirin.start
  @@ Kirin.static assets
  @@ Kirin.compress
  @@ Kirin.router [
       Kirin.get "/" home;
       Kirin.get "/robots.txt" (Kirin.file "robots.txt");
     ]
```

`url` returns `/assets/app.3f2a9c1d.css`. The name has the beginning of the hash
of the file in it, so browsers keep it for a year without asking. When the file
changes, the pages name another URL. `/assets/app.css` works too, and browsers ask
each time whether it is still the same.

`load_exn` reads the directory once, when the program starts. In development use
`Kirin.Static.live ~at:"/assets" "public"`, which looks at the disk for each
request. Names that start with a dot, such as `.env`, are not shown.

Files that not everybody may see need `~for_one_user:true`, or a CDN keeps them. For
an application in one page there is `Kirin.get "/*" (Kirin.Static.page files
"index.html")`. Both are in the [API reference](docs/API.md#static-files).

## Caching

```ocaml
(* Browsers may show a post for a minute without asking, a CDN for ten. *)
let blog = Kirin.scope "/posts"
  [ Kirin.cache_control (Kirin.Cache_control.public ~s_maxage:600 60) ]
  [ Kirin.get "/:id" show_post ]
```

A page that sets a cookie is only for the browser that gets it, and an error is
kept by nobody, whatever the policy says.

`Kirin.etag` compares each page with what the client has already, and answers with
a 304 without a body when it is the same. The handler still makes the page. One
that knows the version first saves that work too:

```ocaml
(* The layout is in the program, and each page names its style sheet. *)
let release =
  Digest.to_hex (Digest.file Sys.executable_name) ^ Kirin.Static.version assets

let show_post req =
  let post = Posts.find (Kirin.param "id" req) in
  Kirin.Conditional.respond req
    ~etag:(Kirin.Etag.weak [ string_of_int post.revision; release ])
    (fun () -> Kirin.html (page post))
```

The tag names everything that the page is made of, so also the user and the language
if the page depends on them. What it leaves out stays old for those who have the page.

`Kirin.Cache` keeps values in memory. When a hundred requests need the same user at
once, one of them asks the database and the others wait for the result:

```ocaml
let users = Kirin.Cache.create ~default_ttl:60. ()

let find_user db id =
  Kirin.Cache.get_or_set_result users id (fun () -> Users.find db id)
```

An `Ok` is kept. An `Error` is not, so the next request asks the database again.

[`examples/site`](examples/site/main.ml) has all of this in one program.

## Templates

Mustache-like syntax with automatic HTML escaping. A template is parsed once,
when the program starts, so a mistake in it stops the start and not a request:

```ocaml
let page = Kirin.template_parse_exn {|
  <html>
  <head><title>{{title}}</title></head>
  <body>
    <h1>Hello, {{name}}!</h1>

    {{#if logged_in}}
      <p>Welcome back!</p>
    {{else}}
      <p>Please log in.</p>
    {{/if}}

    <ul>
    {{#each items}}
      <li>{{name}} - {{price}}</li>
    {{else}}
      <li>Sold out</li>
    {{/each}}
    </ul>

    {{{raw_html}}}  <!-- Unescaped -->
  </body>
  </html>
|}

let handler _req =
  let ctx = Kirin.template_context_of [
    ("title", `String "My Shop");
    ("name", `String "Alice");
    ("logged_in", `Bool true);
    ("items", `List [
      `Assoc [("name", `String "Widget"); ("price", `String "$9.99")];
      `Assoc [("name", `String "Gadget"); ("price", `String "$19.99")];
    ]);
    ("raw_html", `String "<b>Bold</b>");
  ] in
  Kirin.template_html ctx page
```

`Kirin.template_parse` returns a `Result` instead, for templates that are read
from files. The error has the line, the column and the reason.

### Template Features

- `{{variable}}` - HTML-escaped interpolation
- `{{{variable}}}` - Raw interpolation (no escaping)
- `{{#if key}}...{{else}}...{{/if key}}` - Conditionals
- `{{#unless key}}...{{else}}...{{/unless key}}` - Inverted conditionals
- `{{#each key}}...{{else}}...{{/each key}}` - Iteration; `{{else}}` is for an empty list
- `{{user.profile.name}}` - Dot notation for nested values
- `{{> name}}` - Partial, another parsed template
- `{{! text }}` - Comment; `{{!-- text --}}` for a text with tags in it

The key in an end tag can be left out: `{{/if}}`. Inside `{{#each}}` a name is
looked up in the item first, then outside of it.

## WebSocket

```ocaml
let echo req =
  Kirin.Websocket.upgrade req (fun ws ->
    Kirin.Websocket.iter (Kirin.Websocket.send ws) ws)

let () = Kirin.start @@ Kirin.router [ Kirin.get "/echo" echo ]
```

`upgrade` answers the handshake, so the handler can still refuse the request
before it. The function gets the messages one after another; pings, the closing
handshake and clients that disappear are dealt with for it. A connection that
also sends on its own account does both in fibers:

```ocaml
let prices req =
  Kirin.Websocket.upgrade req (fun ws ->
    Eio.Fiber.first
      (fun () -> Kirin.Websocket.iter change_filter ws)
      (fun () ->
        while true do
          Kirin.Websocket.send ws (Text (next_price ()))
        done))
```

Only pages from the same host may connect, unless `~origins` says otherwise.
Browsers send cookies along with a handshake from any page.

A connection belongs to the domain that serves it, and `Kirin.start` serves from
several: do not keep connections in a table to send to them from elsewhere. Let
every connection send for itself what is published in a `Kirin.Hub`, whose
documentation has a chat room as an example. Compression (`permessage-deflate`)
is not supported.

## Server-Sent Events (SSE)

A page that shows how things are, and keeps up with what changes:

```ocaml
let scores : Score.t Kirin.Hub.t = Kirin.Hub.create ()

(* From anywhere, in any domain. It never waits for a client. *)
let goal score =
  Store.save score;
  Kirin.Hub.publish scores score

let live req =
  Kirin.Sse.follow scores req
    ~snapshot:(fun () -> [ Kirin.Sse.event "all" (Score.list_to_json (Store.all ())) ])
    ~event:(fun score -> Some (Kirin.Sse.event "score" (Score.to_json score)))
```

```javascript
const events = new EventSource("/scores")
events.addEventListener("all", e => replace(JSON.parse(e.data)))
events.addEventListener("score", e => update(JSON.parse(e.data)))
```

After a broken connection the browser comes back by itself and goes on where it
was. A client that has missed more than the hub keeps gets the snapshot again.

A response with an end, such as the progress of a job, needs no hub:

```ocaml
let export _req =
  Kirin.Sse.stream (fun send ->
    Export.run ~progress:(fun percent ->
      send (Kirin.Sse.event "progress" (string_of_int percent))))
```

Over HTTP/1.1 a browser opens only about six connections to a host, for all its
tabs together, and each event stream takes one of them.

## File Uploads

```ocaml
type document = { title : string; file : Kirin.Multipart.file }

let document =
  Kirin.Schema.(
    let+ title = field "title" (string ~min_length:1 ())
    and+ file = field "document" file in
    { title; file })

(* The whole form is in memory, at most 10 MiB *)
let upload_handler = Kirin.validated_form document (fun { title; file } _req ->
  save title file.content;
  Kirin.json (`Assoc [("bytes", `Int (String.length file.content))]))

(* The same form with a file of up to 100 MB *)
let large_upload_handler req =
  Kirin.Request.set_body_limit 100_000_000 req;
  upload_handler req
```

For files that do not fit into memory, `Kirin.Multipart.iter` hands over each part
while it arrives. Its documentation has an example that saves them, and deletes
them again when the upload breaks off.

The file name comes from the client. It has no directories, but store the file
under a name of your own. [`examples/streaming`](examples/streaming/main.ml) does
so with files of up to 100 MiB, and shows them again as downloads.

## Cookies

A cookie is declared once, when the program starts. The declaration sets, reads
and deletes it.

```ocaml
let theme = Kirin.Cookie.make ~max_age:(365 * 24 * 3600) "theme"

(* The user can read a signed cookie, but not change it, use its value under
   another name or use it longer than [valid_for]. *)
let login =
  let key = Kirin.Cookie.Signed.key (Sys.getenv "COOKIE_KEY") in  (* openssl rand -hex 32 *)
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

Cookies are `Secure`, `HttpOnly` and `SameSite=Lax` unless the declaration says
otherwise. For development over plain HTTP, declare them with `~secure:false` and
a name that does not start with `__Host-`.

A logout deletes the cookie in the browser. A copy that someone else made works
until it expires. To end a login everywhere, keep it on the server, for example
with `Kirin_auth.Session`.

## Philosophy

1. **Curated Stealing** - Why innovate when you can adapt? We take proven patterns from Rust, JS, and OCaml communities.
2. **Direct-Style (Eio)** - Replacing the old monadic ways with modern, direct concurrency.
3. **Frontend Orchestration** - Integrating the JS ecosystem rather than fighting it.
4. **Algebraic Composition** - Because `@@` is just too good to pass up.

## Documentation

- [API Reference](docs/API.md)
- [Design Document](docs/DESIGN.md)
- [Roadmap](docs/ROADMAP.md)

## License

MIT
