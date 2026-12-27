# Kirin

**The Shameless Copycat: Best Ideas from Dream, Axum, and Next.js—now in OCaml 5.**

Kirin doesn't reinvent the wheel. It steals the best patterns from the industry and implement them on top of **OCaml 5's Direct-style (Eio)**. It's a curated collection of proven web architectures tailored for the multicore era.

- **Dream's API** (DX)
- **Axum's Routing** (Architecture)
- **Next.js's SSR** (Framework integration)
- **Relay's Data-fetching** (Protocol)

```ocaml
let hello req =
  let name = Kirin.param "name" req in
  Kirin.page Kirin.Html.(html [] [ body [] [ h1 [] [ textf "Hello, %s!" name ] ] ])

let () = Kirin.start ~port:8000
  @@ Kirin.router [
       Kirin.get "/" (fun _ -> Kirin.text "Hello, Kirin!");
       Kirin.get "/hello/:name" hello;
       Kirin.get "/api/users/:id" (fun req ->
         match int_of_string_opt (Kirin.param "id" req) with
         | Some id -> Kirin.json (`Assoc [("id", `Int id)])
         | None -> Kirin.not_found ());
     ]
```

## Features

### Core Web Framework
- **Direct-style async** - No Lwt monads, just functions
- **Routing** - The most specific pattern wins, in whatever order the routes are; HEAD, OPTIONS, 405 and `Allow` are answered by the router
- **Errors in one place** - A handler returns a problem (RFC 9457), and one function decides how all of them look
- **Typed input** - One declaration reads JSON, forms and query strings into OCaml values
- **OpenAPI** - The declaration of a route checks its requests, and makes the document of the API
- **Middleware composition** - `@@` operator for chaining
- **Several cores** - `domains = 4` runs handlers on four cores of one process, and `Kirin.Owner` lets a program keep its state on one of them without locks
- **Limits** - For each client, and for all of them together: who reads nothing has to go before anybody is refused
- **Stopping in order** - After SIGTERM running requests end, then the program cleans up
- **Logs, metrics and traces** - One line about each request, one id in all that is written for it, numbers for Prometheus, spans for OpenTelemetry
- **WebSocket support** - RFC 6455 compliant
- **Server-Sent Events** - Real-time streaming
- **HTTPS and HTTP/2** - Certificates are renewed while the server runs; clients that can speak HTTP/2 do (`kirin-tls`)
- **HTTP client** - Asks other servers, with a limit for every wait; reads event streams (`kirin-client`)
- **MCP** - Tools, resources and prompts for programs that work with language models
- **WebRTC signaling** - Rooms in which browsers find each other, to talk directly
- **HTML from functions** - With a type of its own, so what a user has typed cannot become an element
- **htmx** - One address for a page and for a part of it, with and without JavaScript
- **Template engine** - Mustache-like syntax with HTML escaping
- **Cookie handling** - Cookies declared once; signed ones carry their name and an expiry
- **Sessions and access** - Data of your own type, in memory or in a database; a check gives the user to the handler
- **Logins at other sites** - Google, Microsoft, GitHub, Discord and any provider of OpenID Connect (`kirin-oauth`)
- **File uploads** - Multipart form-data parsing
- **Static files** - URLs with the hash of the file, gzip, ranges
- **Rate limiting** - So many requests in so many seconds for each client, or so many a day
- **Behind a proxy** - Who asks, for which host and whether over HTTPS, from the proxies that you name
- **Compression** - gzip for the clients that take it, and others such as zstd with a library of yours
- **Conditional requests** - 304 for what a client has already, 412 for a lost update
- **Cache-Control** - One policy for a group of routes
- **Tests** - Handlers as servers on a network in memory, with real clients and a clock that nobody waits for

### Components
- **Streaming** - Downloads and uploads that are never whole in memory
- **Connection Pool** - Lends connections to fibers on every domain, closes idle and broken ones
- **Database** - PostgreSQL and SQLite through Caqti: transactions, time limits, migrations (`kirin-db`)
- **Cache** - Values in memory with an expiry; requests that need the same one share the work
- **Schedule** - Work every so many seconds or once a day, never twice at once, with longer pauses after failures

## Installation

```bash
opam pin add kirin git+https://github.com/jeong-sik/kirin.git
```

That is a server for OCaml 5.2 or newer. It brings no database and no TLS, and nothing in it
asks for a C library of the system.

What needs more libraries is a package of its own. For those, let opam know all packages of
the repository, and install the ones that you use:

```bash
opam pin add --no-action git+https://github.com/jeong-sik/kirin.git
opam install kirin kirin-tls kirin-postgresql
```

| Package | For |
|---|---|
| `kirin-tls` | HTTPS |
| `kirin-client` | Requests to other servers |
| `kirin-testing` | The tests of an application, without sockets |
| `kirin-oauth` | Logins at other sites, JSON Web Tokens |
| `kirin-db` | PostgreSQL and SQLite, migrations, sessions in a table |
| `kirin-postgresql` | The driver for PostgreSQL, with `kirin-db` |
| `kirin-graphql` | GraphQL over HTTP, subscriptions, Relay |
| `kirin-grpc` | gRPC |
| `kirin-webrtc` | An end of a WebRTC connection, for experiments |
| `kirin-browser` | Pages written in OCaml, with js_of_ocaml |

Some libraries that they need are not in opam-repository. opam names them and asks whether to
pin them too: say yes.

## Quick Start

Create `main.ml`:

```ocaml
let () = Kirin.start ~port:3000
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
  show_post ~user_id ~post_id)

(* All that follows: ["css"; "main.css"] for /assets/css/main.css *)
Kirin.get "/assets/*" (fun req -> asset (Kirin.rest req))
```

Parameters are decoded: `/users/J%C3%BCrgen` has the `id` `Jürgen`. They are what
somebody typed. `Kirin.Html` and templates show them as they are, and a page that is put
together from strings needs `Kirin.Template.html_escape` for each of them.

The order of the routes does not matter. `/users/new` goes before `/users/:id`,
and `/users/:id` before `/users/*`. Two routes for the same requests stop the
program when it starts.

### Scoped Routes

```ocaml
let auth_middleware handler req =
  match Kirin.header "Authorization" req with
  | Some token when is_valid token -> handler req
  | _ -> Kirin.problem `Unauthorized

let admin_routes = Kirin.scope "/admin" [auth_middleware] [
  Kirin.get "/dashboard" dashboard_handler;
  Kirin.get "/users" users_handler;
  Kirin.post "/users" create_user_handler;
]

let routes = Kirin.router (
  [Kirin.get "/" home_handler] @ admin_routes
)
```

Everything below `/admin` belongs to the scope and goes through the middlewares,
also a path that has no route: without a token the answer is 401 and never 404, and
a route for `/*` outside of the scope does not get it. For middlewares on some routes
without a common prefix there is `Kirin.through [middleware] routes`.

## Request Handling

```ocaml
(* Path parameters *)
let id = Kirin.param "id" req             (* string: the pattern has it *)

(* Query parameters *)
let page = Kirin.query "page" req         (* string option *)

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

(* The handler runs only when the body fits. Otherwise the answer is a 400 with
   all errors: {"title":"Bad Request","status":400,"detail":"name is required",
   "errors":[{"path":"name","message":"is required","code":"required_field"}]} *)
let create = Kirin.validated (Kirin.Schema.obj user) (fun user _req ->
  Kirin.text ("hello " ^ user.name))

let create_from_form = Kirin.validated_form user (fun user _req ->
  Kirin.redirect ("/users/" ^ user.name))
```

`Kirin.validated_query` reads the query string, and `Kirin.Schema.json_schema`
writes the declaration as JSON Schema. `Kirin.validated` answers 415 unless the
`Content-Type` says that the body is JSON, so a form on another site cannot use it.

A route can say in the same way what it reads and what it answers. Then it is in an
OpenAPI 3.1 document, together with the others that do so:

<!-- with module Users : sig val rename : int -> string -> bool end -->
```ocaml
module Api = Kirin.Api

let rename =
  Api.put "/users/:id"
    Api.(
      let+ id = path Kirin.Schema.(field "id" (int ()))
      and+ name = json Kirin.Schema.(obj (field "name" (string ~max_length:100 ()))) in
      (id, name))
    ~answers:[ Api.empty `No_content; Api.problem `Not_found ]
    (fun (id, name) _req ->
      if Users.rename id name then Kirin.empty `No_content else Kirin.not_found ())

let routes = [ rename; Kirin.get "/" home ]

let () = Kirin.start
  @@ Kirin.router
       (Kirin.get "/openapi.json" (Api.document ~title:"Users" ~version:"1" routes) :: routes)
```

[OpenAPI](docs/API.md#openapi) in the reference has the rest, also a page that shows the
document to people. `examples/api` is a whole program.

## Response Helpers

```ocaml
(* Basic responses *)
Kirin.html "<h1>Hello</h1>"
Kirin.text "plain text"
Kirin.json (`Assoc [("status", `String "ok")])
Kirin.json_string {|{"already": "serialized"}|}
Kirin.data ~content_type:"image/svg+xml" svg

(* Status codes *)
Kirin.empty `No_content
Kirin.json ~status:`Created (`Assoc [("id", `Int 7)])

(* Errors: see "Errors" below for how they look *)
Kirin.not_found ()
Kirin.bad_request ~detail:"The date is in the past." ()
Kirin.problem `Conflict ~detail:"Somebody else has this seat."

(* Redirects: 303, which is right after a form, or another one *)
Kirin.redirect "/account"
Kirin.redirect ~status:`Permanent_redirect "/new-address"

(* Modify responses *)
Kirin.html "content"
|> Kirin.set_header "Cache-Control" "no-store"   (* this one instead of any before *)
|> Kirin.add_header "Vary" "Accept-Language"     (* one more *)

(* Cookies *)
Kirin.html "content"
|> Kirin.set_cookie theme "dark"
|> Kirin.set_cookie_signed login "user-42"

Kirin.redirect "/"
|> Kirin.delete_cookie_signed login

(* HTML from functions: see "HTML" below *)
Kirin.page Kirin.Html.(html [] [ body [] [ text "Hello" ] ])
Kirin.fragment Kirin.Html.(li [] [ text "one more row" ])
```

## Running a Server

`Kirin.start` is for a program that is nothing but a server. One that opens a
database first starts Eio itself, and calls `Kirin.run`:

```ocaml
let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let db = open_database ~sw ~env in
  let health = Kirin.Health.create [ ("database", Kirin_db.health_check db) ] in
  Kirin.run ~sw ~env ~host:"0.0.0.0"
  @@ Kirin.router (Kirin.Health.routes health @ routes db)
```

- A server listens on 127.0.0.1, which only the same machine reaches. In a
  container it needs `~host:"0.0.0.0"`.
- `Kirin.Settings.from_environment` reads `PORT` and the like with a
  [schema](#typed-input), and ends the program with a list of all that is missing or
  wrong.
- One core runs the handlers. `{ Kirin.default_config with domains = 4 }` takes
  more. Handlers then run at the very same time, and what they share needs a lock.
  `Kirin.Owner` is for [state that stays on one core](./docs/API.md#several-domains).
- `~tls:(Kirin_tls.server certificate)` is HTTPS, and HTTP/2 for clients that can:
  [API.md](./docs/API.md#https).
- SIGTERM and Ctrl-C stop it. Running requests get their responses, WebSockets and
  the streams of `Kirin.Sse.follow` end, and `Kirin.run` returns. What belongs to
  `sw`, such as the database, is closed after that.

[API.md](./docs/API.md#stopping) has the settings, and how long Docker,
Kubernetes and others wait for a program to stop.

## Logs, Metrics and Traces

The server writes one line about each request when it is over, text for a terminal and JSON
for everything else:

```text
2026-12-26T09:30:00.123Z INFO  GET /users/42 200 3.2ms 512B 203.0.113.7 request=0b2f5c1d9e4a47c08f6d3b7a1c5e9f24
```

Whatever is written while a request is served has the same id, also in a view, and the
response has it as `X-Request-Id`. Metrics for Prometheus and traces for OpenTelemetry are
settings of the server:

```ocaml
let metrics = Kirin.Metrics.create ()

(* For a look at the spans on your own machine *)
let export ~env spans =
  let json = Kirin.Trace.otlp spans ~resource:[ ("service.name", `String "shop") ] in
  Eio.Flow.copy_string (Yojson.Safe.to_string json ^ "\n") (Eio.Stdenv.stdout env)

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let config =
    { Kirin.default_config with
      metrics = Some metrics; tracer = Some (Kirin.Trace.create (export ~env)) }
  in
  Kirin.run ~sw ~env ~config
  @@ Kirin.router (Kirin.get "/metrics" (Kirin.Metrics.handler metrics) :: routes)
```

[API.md](./docs/API.md#logs-metrics-and-traces) says how to write lines, numbers and spans of
your own.

## Errors

A handler says what is wrong. How that looks is decided in one place, for the
errors of handlers and for those of Kirin itself: a path without a route, a
method that a path does not have, input that does not fit, a body that is too
long, an exception, a handler that takes too long.

<!-- with
module Layout : sig val page : Kirin.Request.t -> title:string -> string end
-->
```ocaml
let error_page req status problem =
  Kirin.html (Layout.page req ~title:(Kirin.Problem.title ~status problem))

let () = Kirin.start ~port:8000
  @@ Kirin.on_problem error_page
  @@ Kirin.router routes
```

Without `on_problem`, browsers get a small page and all others JSON
(`application/problem+json`, RFC 9457):

```json
{"title": "Conflict", "status": 409, "detail": "Somebody else has this seat."}
```

The text of an exception goes to the log and never to the client.

## Middleware

Middlewares are handler transformers: `handler -> handler`

```ocaml
let () = Kirin.start ~port:8000
  @@ Kirin.security_headers    (* No frames of other sites, no guessing of types *)
  @@ Kirin.cors (`Only [ "https://app.example.com" ]) (* Pages that may read responses *)
  @@ Kirin.compress            (* gzip *)
  @@ Kirin.etag                (* 304 for a page that the client has already *)
  @@ Kirin.on_problem error_page (* How errors look *)
  @@ Kirin.rate_limit 300 ~per:60. (* 300 requests a minute for each client *)
  @@ Kirin.router routes
```

### Custom Middleware

```ocaml
let auth_middleware : Kirin.middleware = fun handler req ->
  match Kirin.header "Authorization" req with
  | Some token when is_valid token -> handler req
  | _ -> Kirin.problem `Unauthorized

(* On every response, also on the one to an exception *)
let with_version : Kirin.middleware =
  Kirin.on_response (fun _req response -> Kirin.set_header "X-Version" version response)
```

An exception of a handler goes through the middlewares as through any other
function. So a transaction around the handler is rolled back, and what comes after
`let response = handler req in` is skipped. `Kirin.on_response` is for what belongs
to every response. `cors`, `cache_control` and `on_problem` are made with it.

### Pages of Other Sites

```ocaml
let () = Kirin.start ~port:8000
  @@ Kirin.cors ~credentials:true (`Only [ "https://app.example.com" ])
  @@ log_in
  @@ Kirin.router routes
```

Pages of `https://app.example.com` may use this API, with the cookies of their users.
`` Kirin.cors `Any`` lets every page read the responses, but without cookies. It can also
be around a few routes only, in a scope.

### Rate Limiting

```ocaml
let login = Kirin.through [ Kirin.rate_limit 5 ~per:60. ] [ Kirin.post "/login" log_in ]

let () = Kirin.start ~port:8000
  @@ Kirin.rate_limit 300 ~per:60.
  @@ Kirin.router (login @ routes)
```

Each address may send 300 requests at once, 5 of them to log in. After that they come
back one by one: another login every 12 seconds, and all 5 after a minute. A request that
comes too early gets a 429, with the seconds until the next one may come.
`Kirin.Ratelimit.daily` is for so many a day, which come back all at once.

### Behind a Proxy

Behind nginx, a load balancer or a CDN, all connections come from the proxy. It writes
into header fields who has asked it, but a client can write the same fields. So name the
addresses of your proxies:

```ocaml
let () = Kirin.start ~port:8000
  @@ Kirin.behind_proxies [ "10.0.0.0/8" ]
  @@ Kirin.canonical "https://example.com" ~from:[ "www.example.com" ]
  @@ Kirin.router routes
```

Then `Kirin.Request.client`, `scheme` and `host` are what the proxy has seen, and a
limit counts for each client. `canonical` sends everybody to one address, also from
`http://` to `https://`.

### A Tool on Your Own Machine

```ocaml
let () = Kirin.start ~port:8000 @@ Kirin.hosts [ "localhost" ] @@ Kirin.router routes
```

A server on `127.0.0.1` is not out of reach: a page of anybody can send your browser
there, and may read the answers if the name of the page leads to `127.0.0.1` a moment
later. `hosts` answers only when `Host` has one of these names. [API.md](./docs/API.md#host-names)
says which other servers need it.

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

<!-- with
module Posts : sig
  type t = { revision : int }
  val find : string -> t
end
-->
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

<!-- with
module Users : sig
  type t
  val find : Kirin_db.t -> int -> (t, string) result
end
-->
```ocaml
let users = Kirin.Cache.create ~default_ttl:60. ()

let find_user db id =
  Kirin.Cache.get_or_set_result users id (fun () -> Users.find db id)
```

An `Ok` is kept. An `Error` is not, so the next request asks the database again.

[`examples/site`](examples/site/main.ml) has all of this in one program.

## HTML

`Kirin.Html` has a function for each element and each attribute:

<!-- with
type seat = { id : string; name : string; free : bool }
-->
```ocaml
open Kirin.Html

let row seat =
  li [ a_id ("seat-" ^ seat.id) ]
    [ a [ a_href (Kirin.Url.path [ "seats"; seat.id ]) ] [ text seat.name ];
      (if seat.free then empty else em [] [ text "taken" ]) ]

let page seats =
  html [ a_lang "en" ]
    [ head [] [ title [] "Seats"; script [ a_src "/app.js"; a_defer ] ];
      body [] [ h1 [] [ text "Seats" ]; ul [] (List.map row seats) ] ]

let show_seats _req = Kirin.page (page (load_seats ()))
```

What they make has a type of its own, and a string gets into it with `text`, or as the value
of an attribute. Both show it as somebody has typed it, whatever is in it.

- `Kirin.Url.path` makes an address from parts that may contain anything. An address that
  begins with `javascript:` leads nowhere.
- `json_script` has data for the scripts of the page. Nothing in the data can end it.
- `raw` takes a string that is HTML already, for example from a Markdown library that removes
  scripts. `a_on`, `a_style`, `inline_script` and `style` take a piece of a program. Nobody can
  escape what a user has typed in these, so a search for the five names finds the places that
  need a second look.

### htmx

With `kirin.htmx` among the `libraries`, one handler sends a part of the page to htmx, and the
page to everybody else:

<!-- with
open Kirin.Html
-->
```ocaml
module Hx = Kirin_htmx

let show_seats req =
  let seats = find_seats (Kirin.query "name" req) in
  Hx.respond ~layout (ul [ a_id "seats" ] (List.map row seats)) req

let search =
  form [ a_action "/seats"; Hx.get "/seats"; Hx.target "#seats"; Hx.swap `Outer_html ]
    [ input [ a_type "search"; a_name "name" ]; button [] [ text "Find" ] ]
```

htmx reads every answer as HTML, also a text, JSON or a file that somebody has uploaded. So
`Hx.only_html` belongs around the router. It leaves downloads to the browser, and makes HTML of
a text.

[`examples/shopping_list`](examples/shopping_list/views.ml) has forms that work with htmx
and without JavaScript. After a mistake they are there again, with what was typed.

## Templates

A template is a text with gaps in it, in a Mustache-like syntax with automatic HTML
escaping. It is parsed once, when the program starts, so a mistake in it stops the start
and not a request:

```ocaml
let page = Kirin.Template.parse_exn {|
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
  let ctx = Kirin.Template.context_of [
    ("title", `String "My Shop");
    ("name", `String "Alice");
    ("logged_in", `Bool true);
    ("items", `List [
      `Assoc [("name", `String "Widget"); ("price", `String "$9.99")];
      `Assoc [("name", `String "Gadget"); ("price", `String "$19.99")];
    ]);
    ("raw_html", `String "<b>Bold</b>");
  ] in
  Kirin.Template.html ctx page
```

`Kirin.Template.parse` returns a `Result` instead, for templates that are read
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

A connection belongs to the domain that serves it, and a server can have
several: do not keep connections in a table to send to them from elsewhere. Let
every connection send for itself what is published in a `Kirin.Hub`, whose
documentation has a chat room as an example. Compression (`permessage-deflate`)
is not supported.

## Server-Sent Events (SSE)

A page that shows how things are, and keeps up with what changes:

<!-- with
module Score : sig
  type t
  val to_json : t -> string
  val list_to_json : t list -> string
end
module Store : sig
  val save : Score.t -> unit
  val all : unit -> Score.t list
end
-->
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

<!-- with
module Export : sig val run : progress:(int -> unit) -> unit end
-->
```ocaml
let export _req =
  Kirin.Sse.stream (fun send ->
    Export.run ~progress:(fun percent ->
      send (Kirin.Sse.event "progress" (string_of_int percent))))
```

Over HTTP/1.1 a browser opens only about six connections to a host, for all its
tabs together, and each event stream takes one of them.

## Asking Other Servers

The package `kirin-client` is an HTTP client. It keeps connections for the next request, and
every wait has an end.

```ocaml
module Client = Kirin_client

let weather client req =
  let query = [ "city", Kirin.param "city" req ] in
  match Client.get client "https://api.example.com/weather" ~query ~retries:2 with
  | Ok { status = `OK; body; _ } -> Kirin.json_string body
  | Ok _ -> Kirin.problem `Bad_gateway
  | Error error ->
    Kirin.Logger.warn "%s" (Client.Error.to_string error);
    Kirin.problem `Bad_gateway

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let client = Client.create ~sw ~env () in
  Kirin.run ~sw ~env (Kirin.router [ Kirin.get "/weather/:city" (weather client) ])
```

An error says whether the other server may have got the request, so a program knows when
it can ask again. [examples/http_client](examples/http_client/app.ml) also passes on an event
stream while it arrives, as a page in front of a language model does, and has tests in which
the test plays the other server.

## Model Context Protocol (MCP)

Programs that work with a language model can use an application over MCP. The
library is `kirin.mcp`:

<!-- with
module Weather : sig
  type t
  val find : string -> days:int -> t option
  val to_string : t -> string
end
-->
```ocaml
module Mcp = Kirin_mcp

let forecast =
  Mcp.tool "forecast" ~description:"The weather of the next days in a city" ~read_only:true
    Kirin.Schema.(
      let+ city = field "city" (string ()) ~description:"in English, such as Seoul"
      and+ days = field ~default:3 "days" (int ~minimum:1 ~maximum:7 ()) in
      (city, days))
    (fun _ (city, days) ->
      match Weather.find city ~days with
      | Some weather -> Ok [ Mcp.text (Weather.to_string weather) ]
      | None -> Error ("There is no weather for " ^ city))

let server = Mcp.server ~name:"weather" ~version:"1.0.0" [ forecast ]
let () = Kirin.start (Kirin.router (Mcp.routes server ~access:Mcp.anyone))
```

`Mcp.anyone` lets every program call that reaches the server. With `Mcp.access` a
function says who is calling, and the tools get to know it. `Mcp.server_for` can
give each caller other tools. Web pages may call only from `localhost`, unless
`~origins` says otherwise.

The same server runs over stdio with `Mcp.stdio`. [examples/mcp_server](examples/mcp_server/main.ml)
does both, and the [API reference](docs/API.md#model-context-protocol) says what is
there and what is not.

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
until it expires. To end a login everywhere, keep it on the server, in a session.

## Sessions and Access

The library `kirin.auth` keeps a login on the server. What a session stores has a type
of your own, and a handler gets it as an argument. So the handler cannot run without the
check:

```ocaml
open Kirin_auth

type login = { user_id : int }

let logins =
  Session.create
    ~store:(Session_store.memory ())  (* or [Kirin_db.Session_store.create db] *)
    ~idle:(30 * 60)
    ~lifetime:(12 * 60 * 60)
    ~to_json:(fun { user_id } -> `Assoc [ ("user_id", `Int user_id) ])
    Kirin.Schema.(
      obj
        (let+ user_id = field "user_id" (int ()) in
         { user_id }))
    "login"

let log_in user_id req = Session.start logins req { user_id } (Kirin.redirect "/account")
let log_out req = Session.stop logins req (Kirin.redirect "/")
let account { user_id } _req = Kirin.text (Printf.sprintf "You are user %d" user_id)

let app =
  Kirin.Cross_origin.protect
    (Kirin.router
       [ Kirin.get "/account" (Auth.require ~login:"/login" (Session.check logins) account);
         Kirin.post "/logout" log_out ])
```

`Cross_origin.protect` refuses what a page of another site makes the browser of a user
send, so forms need no token.

The library also has hashes for passwords, checks for API keys and JSON Web Tokens, and
logins with Google, Microsoft, GitHub, Discord and any provider of OpenID Connect. See the
[API reference](docs/API.md#sessions).

## Testing

A handler is a function, and `Kirin.Server.answer` gives its response to one request. For
several requests, for time, streams, WebSockets and other servers there is `kirin-testing`:
a network in memory, whose servers are handlers.

<!-- with
module My_app : sig val routes : client:Kirin_client.t -> Kirin.handler end
-->
```ocaml
module Client = Kirin_client
module T = Kirin_testing

let a_login () =
  T.run @@ fun t ->
  T.serve t "https://accounts.example" fake_accounts;
  T.serve t "http://localhost" (My_app.routes ~client:(T.client t));
  let ann = T.visitor t in
  let fields = Client.form [ "name", "ann" ] in
  let page = T.ok (Client.post ann "http://localhost/login" ~body:fields ~redirects:1) in
  assert (page.body = "Hello, ann");
  T.sleep t (31. *. 86_400.);
  let page = T.ok (Client.get ann "http://localhost/") in
  assert (page.status = `See_other)
```

The month in it takes no time. What goes wrong is an exception, so every test framework
can run it. The [API reference](docs/API.md#testing) says what else there is.

## Philosophy

1. **Curated Stealing** - Why innovate when you can adapt? We take proven patterns from Rust, JS, and OCaml communities.
2. **Direct-Style (Eio)** - Replacing the old monadic ways with modern, direct concurrency.
3. **Frontend Orchestration** - Integrating the JS ecosystem rather than fighting it.
4. **Algebraic Composition** - Because `@@` is just too good to pass up.

## Documentation

- [API Reference](docs/API.md)
- [`examples/board`](examples/board/main.ml), an application of a few small files: the tasks
  of a team in a database, with pages for people, an API for programs, tools for language
  models, and a test of all three
- [Design Document](docs/DESIGN.md)

## License

MIT
