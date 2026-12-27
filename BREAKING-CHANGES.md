# Breaking Changes

This document lists breaking changes and how to migrate. When the compiler does not know a
name any more, look for it here, or for its module.

## Unreleased

### What needs more libraries is a package of its own

`kirin` brought Caqti, GraphQL, gRPC, WebRTC and TLS with it, whether a program used them or
not (#68). Each of these parts is a package now, and `kirin` is a server without them (#193).
The name of a package is also the one of its library. The module has an underscore:

| Before | Package | Now |
|---|---|---|
| `Kirin.Db`, `Kirin.Migrate` | `kirin-db` | `Kirin_db`, `Kirin_db.Migrate` |
| `Kirin.Graphql`, `Kirin.Graphql_relay` | `kirin-graphql` | `Kirin_graphql`, `Kirin_graphql.Relay` |
| `Kirin.Grpc` | `kirin-grpc` | `Kirin_grpc` |
| `Kirin.WebRTC` | `kirin-webrtc` | `Kirin_webrtc` |
| `Kirin.WebRTC.Signaling` | `kirin` | `Kirin.Signaling` |
| `Kirin_auth.Oauth2`, `Kirin_auth.Jwt` | `kirin-oauth` | `Kirin_oauth.Oauth2`, `Kirin_oauth.Jwt` |
| the library `kirin.browser` | `kirin-browser` | `Kirin_browser`, as before |
| `Kirin.Testing` | `kirin-testing` | `Kirin_testing`, [with other functions](#kirin-testing-takes-the-place-of-kirintesting) |

```dune
; Before
(libraries kirin caqti-driver-postgresql)

; After
(libraries kirin kirin-db kirin-postgresql)
```

A program that uses a module often gives it a short name, such as `module Db = Kirin_db`.
Where this document says `Db`, `Migrate`, `Graphql`, `Jwt` or `Oauth2`, it is about the
modules of these packages.

`Grpc.start_unified` is gone, with `unified_config`, `default_unified_config` and
`bridge_context`. It started the gRPC server and nothing for the HTTP handler that it took.
A program runs both next to each other, as the [API guide](docs/API.md#grpc) shows.

### Kirin serves HTTP itself, and its limits are in one place

`cohttp` and `cohttp-eio` are gone (#159). `Kirin.start`, `Kirin.run`,
`Kirin.Server.serve` and handlers are written as before. These parts changed:

**Limits.** The settings of the server that say how long it waits for a client,
and how much it takes, are one record, `Kirin.Limits.t`. `Server.config` has it
as `limits`.

| Before | Now |
|---|---|
| `request_timeout` | `limits.handler`: the time a handler has, without the time it waits for the request body |
| `write_timeout` | `limits.write`: the time a client has to take each 64 KiB of a response |
| `max_body_size` | `limits.body_size` |

```ocaml
(* Before *)
let () = Kirin.start ~request_timeout:60. ~max_body_size:1_000_000 routes

(* After *)
let limits = { Kirin.Limits.default with handler = 60.; body_size = 1_000_000 }
let () = Kirin.start ~config:{ Kirin.default_config with limits } routes
```

Some routes can have their own: `Kirin.through [ Kirin.time_limit 120. ] routes`,
and `Request.set_body_limit` in a handler.

There are limits where there were none: 75 seconds for a connection between two
requests, 10 seconds and 64 KiB for the head of a request, 20 seconds and one
more for every 500 bytes for its body, 1,000 open connections
(`config.max_connections`). A client that uploads slower than that gets a 408.
With 10,000 requests at the same time (`config.max_requests`), or 256 MiB of responses
that wait for their clients (`config.max_unsent`), the next request gets a 503.
Behind a load balancer, `limits.idle` has to be longer than the time the
balancer keeps its connections.

**`env`.** `Kirin.run` and `Kirin.Server.serve` also read `mono_clock` from
`env`. The `env` of `Eio_main.run` has it.

**Requests in tests.** `Request.make` takes what a test has at hand:

```ocaml
(* Before *)
let raw = Http.Request.make ~meth:`POST ~headers:(Http.Header.of_list headers) "/users" in
let body_source = Eio.Buf_read.of_string body in
Kirin.Request.make ~peer ~raw ~body_source

(* After *)
Kirin.Request.make `POST "/users" ~headers ~body
```

**Fields of a request.** `Request.t` is private: its fields can be read, and
`with_meth`, `with_params` and `with_ctx` make changed copies. The fields `uri`,
`raw`, `body_source` and `cached_body` are gone. Use the functions `Request.uri`,
`Request.target` and `Request.body_source`. The last one now is an
`Eio.Flow.source`, not an `Eio.Buf_read.t`:
`Eio.Buf_read.of_flow ~max_size (Request.body_source req)` makes one.

**A response has a third kind of body,** `Upgrade`, for the status 101. Code
that matches on `Response.body` needs a case for it. A 101 without it is
answered with a 500, because nobody would serve the connection after it.
`Response.unsafe_header_name` is gone. The constructors refuse every header name
and value that HTTP does not allow, not only those with a line break.

**WebSocket.** `Websocket.upgrade` replaces everything that `Kirin.Websocket` had:

```ocaml
let echo req =
  Kirin.Websocket.upgrade req (fun ws ->
    Kirin.Websocket.iter (Kirin.Websocket.send ws) ws)
```

`Kirin.websocket`, `Websocket.middleware`, `Websocket.handler` and
`ws_echo_handler` sent the 101 and called `on_open`, but nothing read the
connection, so no message ever reached `on_message`. They are gone, and so are
the functions for single frames and handshakes: `Websocket.encode_frame`,
`decode_frame`, `text_frame` and the like, `Websocket.upgrade_response`,
`Kirin.ws_*`, `Kirin.is_websocket_upgrade` and `Kirin.websocket_upgrade`. The
library `ws-direct-core`, which Kirin uses, has functions for frames.

A page from another host than the one it connects to gets a 403 now. Pass
`~origins` to let it in.

**What clients see:**

- A request that two servers could read in two ways gets a 400, and the
  connection closes: several lengths, a length next to chunks, a missing or
  repeated Host, a bare line feed in the head, `..` in the path.
- An error of the server is a [problem](#errors-are-problems-and-one-function-decides-how-they-look),
  for malformed requests too. The 413 has no `max_bytes` any more; its text says
  the limit.
- After a 500 the connection goes on, if the rest of the request could be read.
- A handler that reads the body of a request with `Expect: 100-continue` makes
  the server send `100 Continue`.
- Every response has a `Date`.

### A server listens on this machine only, in one domain, and stops on a signal

`Kirin.start` and `Kirin.run` do the same now, and every setting is in `config`
(#166). `run` is for a program that starts Eio itself, for example to open a
database first.

**Address.** Without a `host` a server listens on 127.0.0.1, so only the same
machine reaches it. Before, it listened on every IPv4 address, also when
`config.host` said otherwise. **A server in a container, or behind a load
balancer on another machine, has to name an address:**

```ocaml
(* Before *)
let () = Kirin.start routes

(* After *)
let () = Kirin.start ~host:"0.0.0.0" routes
```

A port that another program has is an error, `Server.Cannot_listen`. Before, a
second Kirin server on the port started without one, and each got some of the
clients. The workers of a `Cluster` need `reuse_port = true`.

**Domains.** One domain runs the handlers. Before, `start` took one for each core,
and two handlers could change the same `ref` or `Hashtbl` at the same time. Where
that cannot happen, or a lock is held, ask for more. `run` takes them too:

```ocaml
(* Before *)
let () = Kirin.start ~domains:4 routes

(* After *)
let () = Kirin.start ~config:{ Kirin.default_config with domains = 4 } routes
```

**Stopping.** After SIGTERM or SIGINT, running requests have 8 seconds, WebSockets
and the streams of `Sse.follow` end, and `run` returns. The program then has 5
seconds for the rest, and is ended by SIGALRM if it is still there. Before, the
signal ended the process in the middle of its work. `config` has the times. A program
that is to go on after its servers calls `Server.go_on ()`. `run ~stop` leaves the
signals alone.

`run` also starts the log writer, as `start` did, so its `env` needs `domain_mgr`. The
`env` of `Eio_main.run` has it. The log writer is a second domain, so `Unix.fork` fails
from then on. Start other processes before that, or with `Eio.Process`.

### `Kirin.Tls_config` is gone

`Kirin.tls_config`, `tls_from_pem`, `tls_dev`, `tls_validate` and `tls_error_string` read a
certificate, and no function of Kirin took what they returned. A server takes `~tls` now,
which the package `kirin-tls` makes:

```ocaml
(* Before *)
let tls = Kirin.tls_config ~cert_file:"cert.pem" ~key_file:"key.pem" ()

(* After *)
match Kirin_tls.Certificate.load ~chain:"cert.pem" ~key:"key.pem" with
| Ok certificate ->
  Kirin.start ~host:"0.0.0.0" ~port:443 ~tls:(Kirin_tls.server certificate) routes
| Error error -> Format.eprintf "%a@." Kirin_tls.Certificate.pp_error error; exit 1
```

`Kirin_tls.Certificate.generate [ "localhost" ]` takes the place of `tls_dev`.

### The most specific route is taken, and the router answers for methods

The order of the routes has no meaning any more (#169). From left to right, a
segment that is there word for word goes before a parameter, and a parameter before
the star. Look at your routes if a general one stood before a special one: the
special one is taken now.

**Errors when the program starts.** `Kirin.router` raises `Invalid_argument` for two
routes with the same method for the same paths, such as `/users/:id` and
`/users/:name`, and names all of them. Before, the second one was never reached.
`Kirin.get` and the others refuse patterns that no path can fit, or that say
something else than they seem to: `users` (no slash), `/a/*/b` (the star is not the
last segment), `/:name.json` (a parameter that is a part of a segment),
`/:id/:id`.

**Answers of the router:**

| Request | Before | Now |
|---|---|---|
| a method that the path does not have | 404 | 405 with `Allow` |
| HEAD | 404 without a route for it | the handler for GET, without the body |
| OPTIONS | 404 without a route for it | 204 with `Allow` |
| `/users/` with a route for `/users`, or the other way round | the route | 308 to the path that has the route |
| a path without a route below the prefix of a scope | 404 | the middlewares of the scope, then 404 |
| the same, when a route outside of the scope fits, such as `/*` | that route | the same |
| `//users`, `/users//7` | the routes for `/users` and `/users/7` | 404 |

**Parameters are decoded.** `Kirin.param` gives `Jürgen` for `/users/J%C3%BCrgen`, and
patterns are written with the characters themselves. A parameter can hold any
character: **escape it with `Kirin.Template.html_escape` before it goes into a page**, and look
at it before it becomes a part of a file name. Remove a `Uri.pct_decode` around it.

**The star.** It stands for whole segments at the end of a pattern, and
`Kirin.rest` gives them as a list. `/files/*` fits `/files/` and all below it.
`/files` has the same path but for the slash, so it is sent to `/files/`.

**Scopes.** A scope has all paths below its prefix, and needs a prefix. For
middlewares without one there is `through`:

```ocaml
(* Before *)
Kirin.scope "" [ only_for_members ] routes

(* After *)
Kirin.through [ only_for_members ] routes
```

A path belongs to the scope whose prefix it is below, and no route outside gets it,
unless that has the prefix in its own pattern. A page for all other paths (`/*`)
is not the answer to `/api/typo` any more when there is a scope `/api`.

A scope applies its middlewares once, and not once for each of its routes. So a
middleware that makes a table when it gets its handler, such as a limiter, has one
table for all routes of the scope.

A middleware of a scope also gets requests that have no route. The parameters of the
prefix are there, but not those of a route: one that needs `Kirin.param "id"` for
`/items/:id` belongs into `through`, or the parameter into the prefix. A prefix
does not end with a slash: `scope "/api"`, not `scope "/api/"`.

**Gone:** `Router.dispatch` and `Kirin.dispatch` (`Kirin.router routes req`),
`Router.find_route`, `match_segments`, `parse_pattern`, `Router.t` and
`Router.segment`. `Router.route` is abstract: `Router.meth` and `Router.pattern` say
what a route is for.

### `query` returns an option, and `param` has no other forms

What a client may leave out is an `option`, and what the pattern guarantees is not
(#169).

| Before | Now |
|---|---|
| `Kirin.query "page" req`, raised without the field | `Kirin.query "page" req`, `None` |
| `Kirin.query_opt` | `Kirin.query` |
| `Kirin.param_opt "id" req`, `Request.param "id" req` | `Kirin.param "id" req` |
| `Request.param_exn` | `Request.param` |

`param` raises `Request.No_parameter` for a name that the pattern does not have. That
is a mistake in the program, and a 500. Only in a middleware of a scope, on a path
without a route, it is a 404.

### A response has one function for each thing

**`with_header` is gone** (#184). It added a header, and read as if it set one: a page
with `Kirin.html page |> Kirin.with_header "content-type" "application/xhtml+xml"` had two
types. Now there are two functions, whose names say what they do.

| Before | Now |
|---|---|
| `with_header name value` | `set_header name value` for a header of which there is one. `add_header name value` for `Vary`, `Link`, `Set-Cookie` and others that may be there several times. |
| `Response.with_headers list response` | `Response.make ~headers:list`, or `set_header` for each |
| `Middleware.with_headers list` | `Kirin.on_response (fun _req response -> Kirin.set_header ... response)` |
| `Response.make ~headers:(Http.Header.of_list list)` | `Response.make ~headers:list`, as in `Response.stream` |
| `redirect_permanent url` | `` redirect ~status:`Permanent_redirect url ``, or `` `Moved_permanently `` as before |
| `Kirin.response_status`, `Kirin.response_header`, `Kirin.response_body` | `Kirin.Response.status_code`, `header`, `body` |
| `Kirin.template_parse`, `template_render` and the others | `Kirin.Template.parse`, `render`, ... |
| `Kirin.template_context_empty` | `Kirin.Template.empty_context` |
| `Kirin.html_escape` | `Kirin.Html`, where every text is escaped, or `Kirin.Template.html_escape` |
| `Kirin.webrtc_connection_state` | `Kirin_webrtc.connection_state` |

**`redirect` sends 303 instead of 302.** A browser gets the next page with GET then. After
a 302 it does so for a POST only: a script that had sent a DELETE sent another DELETE to
the next page. Pass `` ~status:`Found `` for a 302. `static` sends 307 instead of 302 to
whoever asks for a directory without the slash at its end.

**`redirect` takes the five statuses of a redirect only.** With any other status it did not
lead anywhere, and now it does not compile. `Response.redirection_of_int` is for a number
that comes from elsewhere. It takes the place of `Kirin_tanstack.Handler.redirect_status_of_int`,
which made a 302 of any other number.

**`redirect` encodes** what no address can contain, such as a space or `가`. An address that
is encoded already stays as it is.

### Errors are problems, and one function decides how they look

`Response.problem` makes an error that has no text yet. The nearest
`Kirin.on_problem` around the handler writes it, and without one the server does: a
small page for a browser, JSON for all others (RFC 9457), by the `Accept` header
(#169). The errors of Kirin itself go the same way.

<!-- with
module Layout : sig
  val error : Kirin.Request.t -> title:string -> Kirin.Response.t
end -->
```ocaml
(* Before *)
Kirin.not_found ~body:"No such user" ()
Kirin.json ~status:`Conflict (`Assoc [ ("error", `String "taken") ])

let () = Kirin.start @@ Kirin.catch (fun exn req -> error_page req exn) @@ routes

(* After *)
Kirin.not_found ~detail:"There is no such user." ()
Kirin.problem `Conflict ~detail:"Somebody else has this seat."

let page req status problem = Layout.error req ~title:(Kirin.Problem.title ~status problem)
let () = Kirin.start @@ Kirin.on_problem page @@ routes
```

**What clients see.** Where a program reads the text of an error, it has to look
at another member. An error that said `{"error":"Not found"}` or `Not Found` is
now `{"title":"Not Found","status":404}` with the type `application/problem+json`.
The answer to input that does not fit has `errors` as before, and `title`,
`status` and `detail` besides. To keep the old text:

```ocaml
Kirin.on_problem (fun _req status problem ->
  Kirin.json (`Assoc [ ("error", `String (Kirin.Problem.title ~status problem)) ]))
```

**Exceptions.** `Kirin.catch`, `Middleware.catch`, `catch_default` and
`default_error_handler` are gone. An exception goes through the middlewares as
before, so that a transaction around the handler is rolled back. In the end it
becomes a 500, and it is written to the log. To answer for an exception of your own,
pass `~on_exception` to `Kirin.router`.

`cors` and `on_problem` see the response to an exception now. A
middleware of your own does with `on_response`:

```ocaml
(* Before *)
let with_version handler req =
  Kirin.with_header "x-version" version (handler req)

(* After *)
let with_version =
  Kirin.on_response (fun _req response -> Kirin.set_header "x-version" version response)
```

**A handler that takes too long** is cancelled, and the response is a 504, which goes
the same way.

**In code that looks into responses:**

- `Response.body` has a new case, `Problem`. `Response.body_to_string` gives its JSON.
- `Response.t` is another type than `Kirin_http.Response.t`. `Response.to_http` makes
  the one of the other.
- `Schema.Error.to_json` is the list of the errors, not an object around it, and
  `Input.to_json` is gone.
- `Connection.request` of `kirin.http` has `time` instead of `set_time_limit`.
- The words after the status are those of the IANA registry: `422 Unprocessable
  Content`. A code that is not there has none.

### The server writes a line about each request

`Kirin.logger`, `Logger.middleware` and `Kirin.timing` are gone (#179). The server writes
one line about each request when it is over, also about one that could not be read, one
that took too long, and a stream or a WebSocket at its end:

```ocaml
(* Before *)
let () = Kirin.start @@ Kirin.logger @@ Kirin.router routes

(* After *)
let () = Kirin.start @@ Kirin.router routes
```

With `on_finished = ignore` in the configuration there are no lines. Another function gets
each request as a value, `Kirin.Finished.t`, and decides what to do with it.

- The query is not in the line, because it can hold a token. `Kirin.Finished.t` has the
  whole head of the request.
- Every response has an `X-Request-Id`, which is `Request.id`. If the application has set
  one, it is replaced. An id that a proxy has given is taken when the program names the
  proxy and the field: `behind_proxies ~id:"X-Request-Id" [ "10.0.0.0/8" ]`.
- `X-Response-Time` is gone. The line, the metrics and the traces have the time until the
  last byte is out, and the header could only say when the handler had returned. This shows
  that to the developer tools of a browser:

```ocaml
let server_timing ~mono_clock handler req =
  let start = Eio.Time.Mono.now mono_clock in
  let response = handler req in
  let took = Mtime.Span.to_float_ns (Mtime.span start (Eio.Time.Mono.now mono_clock)) in
  Kirin.add_header "server-timing" (Printf.sprintf "app;dur=%.1f" (took /. 1e6)) response
```

### `Logger` has fewer names

`info`, `debug`, `warn`, `error` and `configure` are called as before. These are gone or
different (#179):

| Before | Now |
|---|---|
| `Fatal` | `Error` |
| `~trace_id` | The lines have the ids of the request and of the trace by themselves |
| `emit level message context trace_id` | `info` and the others |
| `shutdown ()` | The last lines are written when the server stops, and when the program ends |
| `config`, `string_of_level` | Nothing |
| `entry.timestamp` | `entry.time` |

- A terminal gets text. Everything else gets JSON, as before. `configure ~format` decides it
  for both.
- In text, the values of `~ctx` come behind the message as `user=ada count=3`. Before, they
  were one JSON object, `context={"user":"ada","count":3}`. In JSON they are where they were.
- In JSON, the ids are `request_id`, `trace_id` and `span_id` next to the message. Before,
  the id of a request was in `trace_id`.
- What libraries write with `Logs` comes out here as well, unless the program has set a
  reporter. `logs` is a new dependency.
- When nobody reads the log, lines are lost and counted. Before, the server waited.
- Kirin requires `yojson` 3.0 or later, whose values are JSON: `Yojson.Safe.t` has neither
  `` `Tuple `` nor `` `Variant `` there, and `Yojson.Safe.to_string` raises for a float that
  is not finite.

### `Metrics` has labels with types, and the server fills it

(#179) A label is a function from a value of the program to a text. Before, labels were
strings, which nobody compared with the names that the metric had been made with.

```ocaml
(* Before *)
let imports = Kirin.Metrics.counter metrics "imports_total" ~help:"Imports." ~labels:[ "result" ] () in
Kirin.Metrics.Counter.inc imports ~labels:[ ("result", "failed") ]

(* After *)
type result = Done | Failed

let imports =
  Kirin.Metrics.counter_by metrics "imports_total" ~help:"Imports."
    [ ("result", function Done -> "done" | Failed -> "failed") ]

let count result = Kirin.Metrics.inc imports result
```

A metric without labels has the value `()`: `Metrics.inc signups ()`.

| Before | Now |
|---|---|
| `Counter.inc ~by:2.` | `inc ~by:2`, a whole number |
| `Gauge.set`, `Gauge.inc`, `Gauge.dec` | `set`, `add` |
| `Histogram.observe`, `Histogram.time` | `observe`, `time ~clock` |
| `Counter.get`, `Gauge.get`, `Counter.reset` | `read` has all values. A test makes a new `create ()` |
| `Summary` | `histogram`. Quantiles that a process computes cannot be put together with those of others |
| `~buckets:[\| 0.1; 1. \|]` | `~buckets:[ 0.1; 1. ]`. Without it there are three more: 0.075, 0.75 and 7.5 |

`Metrics.middleware`, `http_metrics` and `normalize_path` are gone. The server counts:

```ocaml
(* Before *)
let app = Kirin.Metrics.middleware (Kirin.Metrics.http_metrics metrics) routes
let () = Kirin.start app

(* After *)
let () = Kirin.start ~config:{ Kirin.default_config with metrics = Some metrics } routes
```

Dashboards and alerts need the new names:

| Before | Now |
|---|---|
| `http_requests_total` | `http_server_request_duration_seconds_count` |
| `http_request_duration_seconds` | `http_server_request_duration_seconds` |
| `http_requests_in_flight` | `http_server_active_requests` |
| `method`, `path`, `status` | `http_request_method`, `http_route`, `http_response_status_code` |

The name of a counter has to end in `_total`, and no two metrics can have the same name.
Both raise `Invalid_argument` when the program starts.

### `Trace` finds its way by itself

(#179) A span is a function around the work. It knows what it is a part of, so nobody has to
pass on a request, and it ends in any case.

```ocaml
(* Before *)
let app = Kirin.Trace.middleware ~exporter:(module Kirin.Trace.Json_exporter) () routes

let show_user req =
  let span = Kirin.Trace.child_span req ~name:"find user" in
  let user = find_user (Kirin.param "id" req) in
  Kirin.Trace.finish span;
  Kirin.html (page user)

(* After *)
(* For a look at the spans on your own machine *)
let export ~env spans =
  let json = Kirin.Trace.otlp spans ~resource:[ ("service.name", `String "shop") ] in
  Eio.Flow.copy_string (Yojson.Safe.to_string json ^ "\n") (Eio.Stdenv.stdout env)

let config ~env =
  { Kirin.default_config with tracer = Some (Kirin.Trace.create (export ~env)) }

let show_user req =
  let user = Kirin.Trace.span "find user" (fun () -> find_user (Kirin.param "id" req)) in
  Kirin.html (page user)
```

| Before | Now |
|---|---|
| `start`, `child_span`, `finish` | `span name fn` |
| `set_attr span ~key ~value` | ``add [ (key, `String value) ]`` |
| `set_error span why` | `set_error why`. An exception is noticed without it |
| `current_span req`, `to_traceparent` | `headers ()`, for a request to another program |
| `parse_traceparent` | The server reads the header |
| `EXPORTER`, `Json_exporter`, `Stderr_exporter` | A function that gets a list of spans. `otlp` makes what OpenTelemetry takes |
| `start_time`, `end_time`, `duration` | `began` and `ended`, in nanoseconds since 1970 |
| `new_trace_id`, `new_span_id`, `span_key` | Nothing |

A response has no `traceparent` any more: the standard has it for requests only.

### `Shutdown` is gone

A server stops by itself (#166). What was a hook comes after `Kirin.run`, or
belongs to a switch, as a database does:

```ocaml
(* Before *)
let () =
  Eio_main.run @@ fun env ->
  Kirin.Time_compat.set_clock (Eio.Stdenv.clock env);
  Eio.Switch.run @@ fun sw ->
  let shutdown = Kirin.Shutdown.create ~timeout:20. () in
  Kirin.Shutdown.on_shutdown shutdown save_state;
  Kirin.Shutdown.run shutdown (fun () ->
    Kirin.run ~sw ~env (Kirin.Shutdown.middleware shutdown routes))

(* After *)
let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  Kirin.run ~config:{ Kirin.default_config with grace = 20. } ~sw ~env routes;
  save_state ()
```

What comes after `run` is skipped when `run` raises, for example because the port is
taken. What has to happen in any case belongs to the switch.

To stop a server from the program itself, give `run` a promise as `~stop` and
resolve it. A handler learns of the end from `Request.stopping`, and
`Request.background` is for work that goes on after the response.

### `Health.create` takes the checks

`Health.register` is gone (#166). The checks run at the same time, and one without
an answer within half a second is `Unhealthy`; `create ~within` changes that.
Before, they ran one after another for as long as they liked, so one database that
did not answer kept a probe waiting until it gave up.

```ocaml
(* Before *)
let health = Kirin.Health.create ()
let () = Kirin.Health.register health "database" (Kirin.Db.health_check db)

(* After *)
let health = Kirin.Health.create [ ("database", Kirin_db.health_check db) ]
```

- `/ready` answers 503 from the moment when the server was told to stop.
- `Health.check t req` returns the status of each check instead of JSON. The checks run
  in the background of the request, and need Eio and a clock: a test calls them in
  `Eio_main.run`, or in `Eio_mock.Backend.run_full` with `Time_compat.set_clock`.
- The status of a check that has raised is `the check failed`. The exception is in the
  log only.
- `ready_status t` is now `ready t req`, a `result`. `is_ready` is gone.
- `live_handler` takes no `t`.
- In the answer of `/ready`, the reason `drain` is `held_back` now, and a failing
  check has the reason `unhealthy`. The JSON of `/health` is as it was.

### `json_body` is strict and returns a typed error

`Request.json_body` and `Kirin.json_body` return `Error of Kirin.Json.error`
instead of `` Error (`Json_parse_error message) `` (#163). The error has the
position and a closed variant for the reason; `Json.error_message` makes one
line of text from it.

Some bodies that Yojson reads are now refused: `NaN`, `Infinity`, comments,
numbers such as `1e400`, invalid UTF-8, half of a surrogate pair in a `\u`
escape, and more than 128 arrays and objects inside each other. The handlers for
GraphQL, MCP and tRPC, and `Jwt.verify`, refuse the same texts.

#### Migration

```ocaml
(* Before *)
match Kirin.json_body req with
| Ok json -> handle json
| Error (`Json_parse_error message) -> Kirin.bad_request ~body:message ()

(* After *)
match Kirin.json_body req with
| Ok json -> handle json
| Error e -> Kirin.bad_request ~detail:(Kirin.Json.error_message e) ()

(* After: a body that is nested deeper *)
Kirin.Json.parse ~max_depth:1000 (Kirin.body req)
```

### `Kirin_trpc.Handler` takes input that has been read

`Handler.parse_query_input` returns a `result` with a message instead of an
`option`. `Handler.handle_mutation` and `Handler.handle_batch` take the JSON
value instead of the text of the body, which `Handler.parse_body_input` reads
(#163). `Kirin_trpc.routes` is as before.

### `form_body` returns pairs and an error

`Request.form_body` and `Kirin.form_body` return
`((string * string) list, Kirin.Urlencoded.error) result` instead of
`(string * string list) list` (#163).

The old type came from Uri, which splits every value at commas. A text field
with a comma in it arrived in pieces. Now each field of the form is one pair,
in the order of the form, and a name that the form repeats, as a group of
checkboxes does, is in the list once per value. A form with more than 1000
fields is an error; answer it with 413.

#### Migration

```ocaml
(* Before *)
let form = Kirin.form_body req in
let comment = List.assoc "comment" form |> List.hd

(* After *)
match Kirin.form_body req with
| Error e -> Kirin.text ~status:`Request_entity_too_large (Kirin.Urlencoded.error_message e)
| Ok form ->
  let comment = List.assoc_opt "comment" form in
  let tags = List.filter_map (fun (name, value) -> if name = "tag" then Some value else None) form in
  Kirin.html (page comment tags)
```

### `query_all` returns a list of every value

`Request.query_all` returns `string list` instead of `string list option`
(#163).

The old function stopped at the first field with the name and split its value
at commas: `?tag=a,b&tag=c` gave `Some ["a"; "b"]`. Now each field with the
name is one value, in the order sent, and a name that was not sent gives `[]`.

`Request.query` and `Kirin.query` return the first value, unsplit. In all of
them, bytes that are not UTF-8 now arrive as U+FFFD, as they do in a form.

#### Migration

```ocaml
(* Before *)
match Kirin.Request.query_all "tag" req with
| None -> all_items ()
| Some tags -> items_with tags

(* After *)
match Kirin.Request.query_all "tag" req with
| [] -> all_items ()
| tags -> items_with tags

(* After: clients that send [?tag=a,b] and mean two tags *)
List.concat_map (String.split_on_char ',') (Kirin.Request.query_all "tag" req)
```

### `Schema` replaces `Validation`

`Kirin.Validation` described JSON with an untyped schema and needed a decoder
next to it, which could say something else. `Kirin.Schema` describes the value
once: the same declaration checks the input, builds the OCaml value, reads
forms and query strings, and writes itself down as JSON Schema (#163).

#### Migration

<!-- with type user = { name : string; age : int option } -->
```ocaml
(* Before *)
let user_of_json json = (* a decoder by hand, or by ppx *)

let user = Kirin.Validation.Type.(obj user_of_json [
  "name" %> string ~min:2 ~max:20 ();
  "age"  %> int ~min:0 ();
])

(* After: every field gives its value, and may be optional *)
let user =
  Kirin.Schema.(
    let+ name = field "name" (string ~min_length:2 ~max_length:20 ())
    and+ age = optional_field "age" (int ~minimum:0 ()) in
    { name; age })

let create = Kirin.validated (Kirin.Schema.obj user) (fun user _req -> save user)
let submit = Kirin.validated_form user (fun user _req -> save user)
let search = Kirin.validated_query paging (fun paging _req -> show (find_users paging))
```

| `Validation` | `Schema` |
|---|---|
| `validate schema json`, `validate_type of_json schema json` | `decode schema json` |
| `validate_string_json`, `validate_body` | `Input.json schema req`, or `Json.parse` and `decode` |
| `validate_query_params` | `Input.query fields req`, or `decode_pairs fields pairs` |
| `object_ ~required [ field ... ]` | `obj (let+ ... and+ ... in ...)` with `field` and `optional_field` |
| `array` | `list` |
| `optional schema` | `nullable schema` for `null`, `optional_field` for a missing field |
| `one_of` | `tagged` where a field names the case, otherwise `any_of`: it takes the first schema that accepts the value, also when another one accepts it too |
| `all_of` | one schema with all the limits, or `map` |
| `any ()`, `null ()` | `json`, `nullable` |
| ``enum [ `String "a"; ... ]`` | `enum [ ("a", A); ... ]` |
| ``enum [ `Int 1; ... ]`` | ``any_of [ map (fun () -> Ok One) (const (`Int 1)); ... ]`` |
| `const` of a fraction, a list or an object | `map` with a comparison |
| `int ~minimum:0 ~exclusive_min:true ()` | `int ~minimum:1 ()` |
| `float ~minimum:0. ~exclusive_min:true ()` | `float ~exclusive_minimum:0. ()` |
| `custom f` | `map f schema` |
| `email ()`, `uuid ()`, `uri ()`, `date ()`, `datetime ()` | ``string ~format:`Email ()``, `` `Uuid ``, `` `Http_url ``, `` `Date ``, `` `Date_time `` |
| `positive_int ()`, `percentage ()` and the like | `int ~minimum:1 ()`, `float ~minimum:0. ~maximum:100. ()` |
| `validated_body of_json schema handler` | `Kirin.validated schema handler`, whose handler gets the request after the value |
| `error.code = "string_too_long"` | `error.code = Too_long { max_length }` |
| `make_error ~path ~code message` | `{ path; code = Refused message }` |
| `error_to_string`, `format_path` | `Error.message`, `String.concat "." error.path` |
| `errors_to_string`, `errors_to_json` | `Error.to_json` |
| `validate_format`, `coerce_string_to_json` | a schema, read with `decode` or `decode_pairs` |

The answer to a request that does not fit is a
[problem](#errors-are-problems-and-one-function-decides-how-they-look). Its member
`errors` has the same shape and the same codes as before, with these exceptions:

- `one_of_none` and `one_of_multiple` are gone with `one_of`, `mapping_error` is
  `custom_validation`, and `schema_too_deep` is `parse_error`.
- A body that is not JSON gets a list of errors like any other, with the code
  `parse_error`, instead of `{"error":"Invalid JSON"}`.
- A body whose `Content-Type` does not say that it is JSON gets a 415 with the code
  `not_json`: see [below](#a-post-of-json-has-to-say-that-it-is-json).
- The path of a parameter in the query string is its name, `page`, and not
  `query.page`.

Some input is judged differently:

- `~pattern` has the syntax of JavaScript instead of OCaml's `Str`: write
  `^(a|b){2}$`, not `^\\(a\\|b\\)\\(a\\|b\\)$`. It is searched anywhere in the text, so
  a pattern without `^` accepts more than before. `$` is the end of the text
  only.
- A date and time needs its offset, `Z` or `+09:00`, as RFC 3339 and the format
  `date-time` of JSON Schema say. For a local time write a `~pattern`.
- Members that the schema does not know are ignored. `obj ~additional:false`
  refuses them, as `Validation.Type.obj` did.
- A member that is there twice is an error.
- `min_length` and `max_length` count characters instead of bytes.
- `3.0` is accepted as a whole number, and `0x10` in a query string is not.
- At most 100 errors are listed, unless `decode` gets `~max_errors`.

### Routes describe themselves, and `Openapi` is gone

`Kirin.Openapi` wrote an OpenAPI 3.0.3 document from a second description of the routes,
and nothing compared it with them. `Kirin.Api` makes routes that say what they read and
what they answer. It reads the requests with the same declaration, and makes an OpenAPI
3.1.1 document of it (#191).

#### Migration

```ocaml
(* Before: a route, and what somebody has written about it *)
let routes = [ Kirin.get "/users/:id" show_user ]

let show_user_operation =
  Kirin.Openapi.(
    operation ~summary:"Shows a user"
      ~parameters:[ path_param ~name:"id" ~schema:(integer ()) () ]
      ~responses:[ (200, response ~description:"The user" ~content:(ref_ "#/components/schemas/User") ()) ]
      ())

(* After: the route says it. [show_user] gets the id as an [int] *)
let show_user_route =
  Kirin.Api.get "/users/:id" ~summary:"Shows a user"
    (Kirin.Api.path Kirin.Schema.(field "id" (int ())))
    ~answers:[ Kirin.Api.answer `OK ~description:"The user" user ]
    show_user

let routes = [ show_user_route ]
let document = Kirin.get "/openapi.json" (Kirin.Api.document ~title:"Users" ~version:"1" routes)
```

| `Openapi` | `Api` |
|---|---|
| `create`, `add_path` | `Api.document ~title ~version routes`, which is a handler |
| `spec_json`, `to_json` | the same handler, or `Api.to_json ~title ~version routes` |
| `to_json_string`, `to_yaml_string` | `Yojson.Safe.pretty_to_string (Api.to_json ...)`. The second one gave JSON too |
| `operation ~summary ~description ~tags ~operation_id` | `~summary`, `~description`, `~tags` and `~id` of the route |
| `path_param`, `query_param`, `header_param` | `Api.path`, `Api.query`, `Api.header` |
| `json_body`, `form_body`, `multipart_body` | `Api.json`, `Api.form`. With a `Schema.file` in it, a form is `multipart/form-data` |
| `response`, `empty_response` | `Api.answer`, `Api.empty`, `Api.data`, `Api.problem` |
| `string ()`, `integer ()`, `object_ ...` and the like | `Kirin.Schema`, the same that reads the request |
| `add_schema`, `ref_` | `Schema.named "User" schema` |
| `add_security_scheme`, `~security` | `Auth.input check`, or `Api.custom ~credentials rule` |
| `swagger_ui`, `redoc` | a route of your own, see [A Page for People](docs/API.md#a-page-for-people) |

`Kirin.Api` has no words for these. `Api.to_json` is a value to which a program can add them:

- for the API: the contact, the license, the terms of service, external documents,
  descriptions of tags, descriptions and variables of servers, and `security` for all routes;
- for a route: `deprecated`, examples, headers of a response, cookies as parameters, and the
  description of a path or of a body;
- for a login: the schemes `OAuth2` and `OpenIdConnect`, and the description of a scheme;
- for a schema: a title, a default value, and a `format` of your own.

A program that reads the document has to know OpenAPI 3.1. In 3.0, `null` and the limits of
numbers are written in another way.

### Templates are parsed once, and a mistake in a template is an error

`Template.render` and `Template.html` take a parsed template, not a string (#164).
`Template.parse` returns a `Result`. `Template.parse_exn` raises
`Invalid_argument` and is meant for templates in the program text: at the top
level of a module it stops the program when it starts. A `partials` function
returns a parsed template too.

Text between two braces that is no tag used to be printed, or read as a
variable without a value. Now `parse` refuses it:

- a `{{` without its closing braces, as in `{{name}`;
- a section that is not closed or closed in the wrong order, a second
  `{{else}}`, and an `{{else}}` or an end tag without a section;
- `{{#key}}...{{/key}}`, which did the same as `{{#if key}}` and was not
  documented;
- tags of other template languages (`{{^key}}`, `{{&key}}`, `{{a|b}}`,
  `{{else if key}}`), keys with spaces, slashes or brackets (`{{first name}}`,
  `{{a/b}}`, `{{x[0]}}`), and `@` names other than `@index`, `@first` and
  `@last`;
- a tag with a no-break space (U+00A0) or another invisible character in it,
  which was a part of the name;
- a comment `{{! ... }}` with a tag in it. It ended with that tag, and the rest
  of it was on the page. Write `{{!-- ... --}}` around tags; such a comment has
  to end with `--}}` now.

Seven things render differently:

- `{{else}}` belongs to the innermost open section. In `unless` and `each` it
  used to be a variable without a value.
- Inside `{{#each}}`, a name that the item does not have is looked up outside
  of it. If a page and some of its items have a `description`, write
  `{{this.description}}` for that of the item. A partial that includes itself for
  the children of an item needs `{{#each this.children}}`, or an item without
  children finds the children of its parent.
- `{{this}}` is the current item, also when the item is an object. A field with
  the name `this` is `{{this.this}}`.
- `10.0` prints `10`, not `10.`, and large numbers keep all digits.
- A number is not cut after 12 digits any more, so the error of a sum shows:
  `9.99 +. 14.99 +. 69.04` prints `94.02000000000001`, not `94.02`. Pass an
  amount as the text of `I18n.format_currency`, or round it before:
  `Printf.sprintf "%.2f"`. `I18n.format_number` keeps all digits, too.
- `0.0` counts as false.
- A byte order mark (U+FEFF) at the start of a template is dropped.

The context is a `Yojson.Safe.t` in every signature. A `Yojson.Basic.t` needs
`(value :> Yojson.Safe.t)`.

Removed: `Template.node`, `render_nodes`, `render_node`, `lookup`,
`value_to_string`, `is_truthy` and `from_string`.

#### Migration

```ocaml
(* Before *)
let template = "{{#admin}}<a href=/admin>{{label}}</a>{{/admin}}{{> footer}}"
let partials = function "footer" -> Some "<footer>{{site}}</footer>" | _ -> None
let handler _req = Kirin.template_html ~partials context template

(* After *)
let page = Kirin.Template.parse_exn
  "{{#if admin}}<a href=/admin>{{label}}</a>{{/if}}{{> footer}}"
let footer = Kirin.Template.parse_exn "<footer>{{site}}</footer>"
let partials = function "footer" -> Some footer | _ -> None
let handler _req = Kirin.Template.html ~partials context page

(* After: a template from a file *)
let load path =
  match Kirin.Template.parse (Kirin.Fs_compat.load path) with
  | Ok page -> page
  | Error e -> failwith (path ^ ": " ^ Kirin.Template.error_to_string e)
```

### The locale is an argument, and an I18n catalogue does not change

`I18n.set_locale`, `I18n.current_locale` and `I18n.set_locale_from_header` are
removed (#164). They kept the locale of a request in the catalogue, which all
requests share. `I18n.translate` needs `~locale`, and `I18n.translator` makes a
translator for one locale.

`create`, `add_translations`, `add_plural`, `set_fallback`, `load_json` and
`load_directory` return a new catalogue and leave the old one as it is. Code
that ignores the result adds nothing.

A locale name has to be a language tag: `ko-KR`, not `ko_KR` or `korean`. Other
names raise `Invalid_argument`. Upper and lower case mean the same.

A text with plural forms shows its form `other` when `translate` gets no
`~count`. It used to show the form for 1. A `count` in `~args` replaces the
number of `~count` in the text.

The type `I18n.translation` is removed; no function used it. The type
`I18n.translator` now has the `unit` argument that `translator_for_header`
always had.

#### Migration

<!-- with
open Kirin
val page : lang:string -> string -> string -->
```ocaml
(* Before *)
let i18n = I18n.create ()
let () = ignore (I18n.add_translations "ko" [ ("hi", "안녕") ] i18n)
let handler req =
  ignore (I18n.set_locale_from_header i18n (Request.header "accept-language" req));
  Response.html (page ~lang:(I18n.current_locale i18n) (I18n.translate i18n "hi"))

(* After *)
let i18n = I18n.create () |> I18n.add_translations "ko" [ ("hi", "안녕") ]
let handler req =
  let header = Option.value (Request.header "accept-language" req) ~default:"" in
  let locale = I18n.detect_locale i18n header in
  Response.html (page ~lang:locale (I18n.translate i18n ~locale "hi"))
  (* So that a cache does not give it to readers of other languages. *)
  |> Response.add_header "vary" "Accept-Language"
```

### Plural forms: `Two`, and no English rule for unknown languages

`I18n.plural_category` returns an option, and the type has a new constructor
`Two` (#164). `None` means that kirin has no rule for the language; such
languages used to get the English rule. `I18n.add_plural` raises
`Invalid_argument` for them. There are rules for 217 languages, listed in
`docs/API.md`.

`add_plural` takes `?two`, and `one` is optional: Korean and Japanese need only
`~other`. Calls that pass `~one` and `~other` compile as before.

Some numbers have another form now:

| Language | Number | Before | Now |
|---|---|---|---|
| Polish | 0, 5-21, 25-31, ... | other | many |
| Czech, Slovak | 22-24, 32-34, ... | few | other |
| Arabic | 2 | few | two |
| Portuguese, not `pt-PT` | 0 | other | one |
| Spanish, French, Italian, Portuguese | whole millions | other | many |
| Croatian, Serbian, Bosnian | 2-4, 21-24, 31-34, ... | other | one, few |
| Hebrew | 2 | other | two |
| Hindi, Persian, Bengali, Zulu, ... | 0 | other | one |

The last three rows are examples. Only 18 languages had a rule. All others used
that of a language with the same first two letters, or the English one, and have
their own now.

A form that a text does not have falls back to `other`, so a Polish text without
`~many` reads the same.

#### Migration

<!-- with open Kirin -->
```ocaml
(* Before *)
let form = match I18n.plural_category "ru" n with
  | One -> "файл" | Few -> "файла" | Zero | Many | Other -> "файлов"

(* After *)
let form = match I18n.plural_category "ru" n with
  | Some One -> "файл" | Some Few -> "файла"
  | Some (Zero | Two | Many | Other) | None -> "файлов"
```

### Translation files are checked when they load

`I18n.load_json` and `I18n.load_directory` return a `Result` (#164). They used to
raise for a missing file or broken JSON, and to skip every value that was not a
string.

Nested objects are groups now: `{"nav": {"home": "Home"}}` has the key
`nav.home`. An object with no other names than `zero`, `one`, `two`, `few`,
`many` and `other` holds plural forms. These are errors:

- a value that is a number, a boolean, a list or `null`;
- a `{{` that is not closed, as in `Hello {{name}`;
- a no-break space or another invisible one between the braces of a placeholder;
- plural forms without `other`, or for a language without a plural rule;
- next to `other` and another plural form, a name that is none, such as `=0`;
- a key that is there twice;
- a file name that is no language tag, such as `ko_KR.json` or `common.json`;
- a directory without a `.json` file.

`I18n.add_translations` and `I18n.add_plural` raise `Invalid_argument` for a text
with a `{{` that is not closed, or with such a space.

#### Migration

<!-- with open Kirin -->
```ocaml
(* Before *)
let i18n = I18n.create () |> I18n.load_directory ~path:"locales"

(* After *)
let i18n =
  match I18n.load_directory ~path:"locales" (I18n.create ()) with
  | Ok i18n -> i18n
  | Error error -> failwith (I18n.load_error_to_string error)
```

### `Accept-Language` is matched by RFC 4647

`I18n.detect_locale` and `I18n.translator_for_header` compare whole parts of a
language tag, not the first two letters (#164). A request for a region finds the
language: `ko-KR` finds `ko`. A request for a language finds a region: `pt`
finds `pt-BR`. A request for one region does not find another: `en-US` alone does
not find `en-GB`.

Languages with several scripts are the exception. There, the usual script of the
region decides: `zh-TW` finds `zh-Hant` or `zh-HK`, and does not find `zh-CN`.

Weights are read by RFC 9110. A language with `q=0` is refused, and one with a
malformed weight is ignored. `I18n.parse_accept_language` leaves both out, and
`*` too.

#### Migration

Browsers send the language after the region (`en-US,en;q=0.9`), but other
clients may send the region alone. If there is one translation per language,
name it after the language alone:

<!-- with open Kirin -->
```ocaml
(* Before: "ko-US" found this one *)
I18n.add_translations "ko-KR" texts

(* After: "ko-US", "ko-KR" and "ko" find this one *)
I18n.add_translations "ko" texts
```

### Numbers, amounts and dates are written as in CLDR

`I18n.format_number`, `I18n.format_currency` and `I18n.format_date` keep their
types and return other texts (#164):

| Call | Before | Now |
|---|---|---|
| `format_number (-123.)` | `-,123` | `-123` |
| `format_number ~locale:"fr" 1234.5` | `1.234,5` | `1 234,5` (U+202F) |
| `format_number ~locale:"ru" 1234.5` | `1.234,5` | `1 234,5` (U+00A0) |
| `format_currency ~currency:"USD" 5.` | `$5` | `$5.00` |
| `format_currency ~currency:"EUR" 5.` | `5 €` | `€5.00` |
| `format_currency ~locale:"ko" ~currency:"JPY" 500.` | `¥500` | `JP¥500` |
| `format_currency ~locale:"pl" ~currency:"PLN" 5.` | `5 PLN` | `5,00 PLN` |
| `format_date ~locale:"en" ...` | `01/05/2024` | `2024-01-05` |
| `format_date ~locale:"ko" ...` | `2024년 01월 05일` | `2024년 1월 5일` |
| `format_date ~locale:"ja" ...` | `2024년 01월 05일` | `2024年1月5日` |
| `format_date ~locale:"fr" ...` | `2024-01-05` | `05/01/2024` |
| `format_date ~locale:"en-GB" ...` | `01/05/2024` | `2024-01-05` |

18 languages have a format, alone and with their main region. Every other locale,
such as `en-GB`, gets `1234.5`, `12.50 EUR` and `2024-01-05`; it used to get the
format of a language with the same first two letters, or the English one.

`en` is the default for `~locale`. Pass `~locale:"en-US"` for dates such as
`01/05/2024`: a British reader takes that one for the first of May.

#### Migration

The space between an amount and its symbol is a no-break space:

<!-- with open Kirin -->
```ocaml
(* Before *)
assert (I18n.format_currency ~locale:"de" ~currency:"EUR" 99.99 = "99,99 €")

(* After *)
assert (I18n.format_currency ~locale:"de" ~currency:"EUR" 99.99 = "99,99\u{a0}€")
```

### A streamed body is a function, and only the server frames it

`Response.body` was `String | Stream of string option Eio.Stream.t |
Producer of (string option Eio.Stream.t -> unit)`. It is now (#155):

<!-- interface of Kirin.Response -->
```ocaml
type body =
  | String of string
  | Stream of { length : int option; write : streamed -> unit }
  | Upgrade of (upgraded -> unit)
  | Problem of Problem.t
```

`write` gets a record with `send`, calls it for every chunk, and returns when the
body is complete. There is no queue and no `None` at the end. `send` returns once
the client's connection took the chunk.

`Kirin.stream` is called as before, with its headers as a list of pairs.
Code that matched on `Producer`, or built a body from an `Eio.Stream.t`, no
longer compiles.

The server decides Content-Length, Transfer-Encoding and Connection from the
body it sends, and ignores those headers on the response. Two values are
kept: `Connection: close` closes the connection after the response, and a
Content-Length on an empty response to HEAD is sent as given. Code that sets
the others can delete that line.

Three behaviours are different for clients:

- When a producer raises, the connection closes without the last chunk. The
  client reports a failed transfer. Before, it saw a complete, shorter body.
  The same happens when a producer cancels a `send`, with a timeout around it
  for example, even if it goes on afterwards.
- When a client closes the connection, the handler or the producer that works
  for it is cancelled, usually within a second. This includes a client that
  closes only its sending side, such as `nc -N`.
- A client that does not take the next 64 KiB of the response within
  `limits.write` seconds (default 60) loses the connection.

Also removed: `stream_read_timeout` in `Server.config` and `Kirin.start`,
`Kirin.stream_to_response`, `Kirin_solid.Streaming.format_chunk` and `end_chunk`,
`Kirin_vue.Streaming.encode_chunked` and `encode_chunked_end`, and the type
`Kirin_vue.Handler.streaming_response`. `Kirin_vue.finish_streaming` and
`Kirin_vue.Streaming.finish` return `unit`. `Kirin_vue.Handler.auth_middleware`
takes a `request_info` where it took a `streaming_response`.

#### Migration

```ocaml
(* Before *)
let numbers _req =
  let fill stream =
    for i = 1 to 3 do Eio.Stream.add stream (Some (string_of_int i)) done;
    Eio.Stream.add stream None
  in
  Kirin.Response.make (`Producer fill)
  |> Kirin.with_header "transfer-encoding" "chunked"

(* After *)
let numbers _req =
  Kirin.stream (fun send ->
    for i = 1 to 3 do send (string_of_int i) done)

(* After: a queue that another fiber fills *)
let from_queue queue =
  Kirin.stream (fun send ->
    let rec next () =
      match Eio.Stream.take queue with
      | Some chunk -> send chunk; next ()
      | None -> ()
    in
    next ())

(* Reading a body in a test *)
let body_of resp = Kirin.Response.body_to_string resp
```

### A cookie is declared once

`Cookie.make` takes the name and the attributes of a cookie. `Cookie.get`,
`set` and `delete`, and the shortcuts `Kirin.cookie`, `set_cookie` and
`delete_cookie`, take what it returns instead of a name and `?attrs` (#162).

What is different besides the arguments:

- Cookies are `Secure`. A browser does not store such a cookie when it
  arrives over plain HTTP. Chrome (89+) and Firefox (75+) make an exception
  for `http://localhost`; Safari has historically not. For development over
  plain HTTP, declare the cookie with `~secure:false`.
- `delete` removes cookies that it used to leave in the browser: those with a
  domain and those with a `__Host-` name.
- `make` raises `Invalid_argument` for a declaration that no browser would
  honour, such as ``~same_site:`None`` with `~secure:false`.
- The same goes for a name with a character that RFC 6265 does not allow, such
  as a blank, `@` or a Korean letter. An app that puts text of its users into a
  name encodes it, as in
  ``Cookie.make ("pref-" ^ Uri.pct_encode ~component:`Generic user)``.
- `~domain` is a host name of letters, digits and hyphens. Write `example.com`
  where the app had `.example.com`: browsers take both for the same domain, and
  `make` raises for the second.
- When a request carries a name twice, `get` returns the first one. Which of
  two cookies a browser sends first is not defined.
- When a release changes the domain or the path of a declaration, browsers keep
  the cookie of before and send both. Give the cookie a new name as well, or
  delete it with the old declaration too, wherever the new one is set or
  deleted.

There is no `expires` attribute; `~max_age` takes seconds.
`Cookie.attributes`, `default_attributes`, `build_set_cookie` and
`parse_cookies` are gone. `get_all` returns all cookies of a request.
Browsers keep the cookies they have, and `get` reads them.

#### Migration

```ocaml
(* Before *)
let attrs =
  { Kirin.Cookie.default_attributes with
    max_age = Some 3600; domain = Some "example.com"; secure = true }

let choose _req = Kirin.redirect "/" |> Kirin.set_cookie ~attrs "theme" "dark"
let read req = Kirin.cookie "theme" req
let reset _req = Kirin.redirect "/" |> Kirin.delete_cookie "theme"

(* After *)
let theme = Kirin.Cookie.make ~max_age:3600 ~domain:"example.com" "theme"

let choose _req = Kirin.redirect "/" |> Kirin.set_cookie theme "dark"
let read req = Kirin.cookie theme req
let reset _req = Kirin.redirect "/" |> Kirin.delete_cookie theme
```

### A signed cookie has a key, a name and an expiry

Signed cookies have their own declaration, `Cookie.Signed.make`. It takes the
key and `valid_for`, the number of seconds for which the server accepts a value
(#162). How long the browser keeps the cookie is another matter. As before, it
forgets the cookie when it closes, unless the declaration has a `~max_age`.

- There is no global secret any more: `Kirin.set_cookie_secret` and
  `Cookie.set_secret` are gone.
- `Kirin.cookie_signed` returns a result that tells a missing cookie, an expired
  one and an invalid one apart.
- `Kirin.delete_cookie_signed` deletes a signed cookie.
- `Cookie.Signed.get` and `Cookie.Signed.set` replace `Cookie.get_signed` and
  `Cookie.set_signed`.
- `Cookie.sign` and `Cookie.verify` are gone. For other signed text, such as a
  link in a mail, there is `Kirin.Signed` (#168); see the second example. An app
  that still has to accept the links it has sent before needs a copy of the old
  `verify` for them.

**Signed cookies that browsers hold from before are ``Error `Invalid``.** Where
they carry a login, every user has to log in once more after the update. So a new
name costs nothing now. One that starts with `__Host-` keeps other subdomains from
setting the cookie.

**Take a new key.** Kirin 2 signed a text without saying what the signature was
for. Where users chose such a text, for example a preference, one of them may have
got a signature that Kirin 3 accepts for a login if the key is the same. A key
needs 32 bytes or more; `Cookie.Signed.key` raises `Invalid_argument` for a
shorter one.

#### Migration

```ocaml
(* Before *)
let () = Kirin.set_cookie_secret (Sys.getenv "COOKIE_SECRET")

let log_in id = Kirin.redirect "/" |> Kirin.set_cookie_signed "login" id
let who req = Kirin.cookie_signed "login" req
let log_out _req = Kirin.redirect "/" |> Kirin.delete_cookie "login"

(* After *)
let login =
  let key = Kirin.Cookie.Signed.key (Sys.getenv "COOKIE_KEY") in  (* a new one *)
  Kirin.Cookie.Signed.make ~key ~valid_for:(7 * 24 * 3600) "__Host-login"

let log_in id = Kirin.redirect "/" |> Kirin.set_cookie_signed login id
let who req =
  match Kirin.cookie_signed login req with
  | Ok id -> Some id
  | Error (`Missing | `Invalid | `Expired) -> None
let log_out _req = Kirin.redirect "/" |> Kirin.delete_cookie_signed login
```

A link in a mail is signed for a purpose and a time, so that a text that was signed
for something else does not pass. One key is enough for cookies and links:

```ocaml
(* Before *)
let link user = user ^ "." ^ Kirin.Cookie.sign user
let user_of_link text = Kirin.Cookie.verify text

(* After *)
let key = Kirin.Signed.key (Sys.getenv "COOKIE_KEY")
let unsubscribe = Kirin.Signed.make ~key ~valid_for:(30 * 24 * 3600) "unsubscribe"
let link user = Kirin.Signed.sign unsubscribe user
let user_of_link text = Result.to_option (Kirin.Signed.verify unsubscribe text)
```

### A session holds one value of your own type

`Session.create` declares a kind of session, once, when the program starts. What a
session stores is a value of a type of your own, which a `Kirin.Schema` reads, and
not a table of texts (#168). There is no middleware any more, and no session id in a
handler:

- `Session.start` begins a session with its data and puts the cookie on the
  response. The id is new each time, so `regenerate` is gone.
- `Auth.require (Session.check sessions)` gives the data to a handler.
- `Session.update` changes them. Two requests at the same time do not lose each
  other's change, and what one of them takes out, the other one does not get.
- `Session.stop` ends the session and removes the cookie.

The last argument of `create` says what the sessions are for, such as `"login"`. No other
kind of session in the same store may have the same text, also not one of another program
with the same database: the id of one kind is not accepted for another one.

A visitor gets a session, and a cookie, when something is stored, and not before.
The middleware made one for everybody, but what the handler of that first request
stored was lost (#135).

The server ends a session `idle` seconds after its last request, and `lifetime`
seconds after its start. Before, it had no end, unless the application called
`cleanup` or passed `~expires_in`.

`Session_store.memory` keeps 100,000 sessions at most. `Kirin_db.Session_store`
keeps them in PostgreSQL or SQLite and comes with its migration. A store of your own
is a record of four functions, `Session_store.t`, which gets a hash of the id.

**All users log in once more after the update.** The cookie is `__Host-session`, not
`kirin_session`, so that other subdomains cannot set it. It is `SameSite=Lax`, not
`Strict`, so that a link from another site does not log anybody out.

**Look for GET routes that change something, and make them POST.** `Strict` protected
them: a link on another site opened them without the cookie. With `Lax` the cookie comes
along, and `Cross_origin.protect` lets every GET pass, so such a link acts in the name of
whoever follows it.

#### Migration

<!-- with open Kirin_auth type user = { id : string } -->
```ocaml
(* Before *)
let store = Session.create_memory_store ()

let log_in user req =
  (match Session.get_id req with
   | Some id -> ignore (Session.set store id "user_id" user.id)
   | None -> ());
  Kirin.redirect "/account"

let log_out req =
  Option.iter (Session.destroy store) (Session.get_id req);
  Session.clear_session_cookie (Kirin.redirect "/")

let account req =
  match Option.bind (Session.get_id req) (fun id -> Session.get store id "user_id") with
  | Some user_id -> Kirin.text ("You are " ^ user_id)
  | None -> Kirin.redirect "/login"

let app = Session.middleware store (Kirin.router [ Kirin.get "/account" account ])

(* After *)
type login = { user_id : string }

let sessions =
  Session.create
    ~store:(Session_store.memory ())
    ~idle:(30 * 60)
    ~lifetime:(12 * 60 * 60)
    ~to_json:(fun { user_id } -> `Assoc [ ("user_id", `String user_id) ])
    Kirin.Schema.(
      obj
        (let+ user_id = field "user_id" (string ()) in
         { user_id }))
    "login"

let log_in user req =
  Session.start sessions req { user_id = user.id } (Kirin.redirect "/account")

let log_out req = Session.stop sessions req (Kirin.redirect "/")
let account { user_id } _req = Kirin.text ("You are " ^ user_id)

let app =
  Kirin.router
    [ Kirin.get "/account" (Auth.require ~login:"/login" (Session.check sessions) account) ]
```

### `Kirin.Cross_origin` takes the place of `Csrf`

Forms need no token (#168). `Kirin.Cross_origin.protect` goes around the application
once, and refuses a request that a page of another site made a browser send. It looks
at `Sec-Fetch-Site`, and for browsers from before 2023 at `Origin` and `Host`. Take
`Csrf.hidden_input` and `Csrf.meta_tag` out of the pages.

GET, HEAD and OPTIONS always pass, so a handler for them must not change anything.
Behind a proxy that changes `Host`, tell `behind_proxies ~host` in which field it writes
the host, or put the origin of the site into `~trusted`. The documentation of the module
says which clients are not protected.

#### Migration

```ocaml
(* Before *)
let app = Csrf.middleware ~secret (fun req -> Session.get_id req) (Kirin.router routes)

let form ~session_id =
  "<form method=\"post\">" ^ Csrf.hidden_input ~secret ~session_id () ^ "...</form>"

(* After *)
let app = Kirin.Cross_origin.protect (Kirin.router routes)
let form = "<form method=\"post\">...</form>"
```

### `Auth` takes the place of `Middleware`

A check finds out who sends a request, and gives a value of a type that the
application chooses. `Auth.require check handler` calls `handler` with it (#168).
`Middleware` put the id of the user into the request as a text, and a handler that
was not behind it found nothing there.

| Before | After |
|--------|-------|
| `Middleware.jwt ~secret` | `Auth.require (Auth.bearer verify)`; `verify` calls `Jwt.verify` |
| `Middleware.session ~store` | `Auth.require ~login:"/login" (Session.check sessions)` |
| `Middleware.api_key ~validate` | `Auth.require (Auth.api_key verify)` |
| `Middleware.optional_jwt ~secret` | `Auth.optional check` |
| `Middleware.require_role` | `Auth.only`, for every kind of login and with roles of your own type |
| `Middleware.any_of` | `Auth.first` |
| `Middleware.get_user_id`, `get_claims` | the first argument of the handler |
| `Middleware.extract_bearer_token` | `Auth.run (Auth.bearer verify)`, which returns what `verify` does |
| `~on_error` | `Error (Auth.Answer response)` from the check |

Somebody who is not known gets a 401 with `WWW-Authenticate`, and somebody who may
not a 403. `on_problem` decides how both look, as with all errors. They never say what
was wrong with a token. `Middleware` logged that as a warning. Now the function that you
give to `bearer` does it, as in the example below. The response of a handler behind a
check gets `Cache-Control: private, no-store`, unless it says something else that keeps
shared caches out.

A key in the query, `Query name`, is gone: addresses end up in logs. `Auth.make` can
read a request in any way.

#### Migration

<!-- with open Kirin_auth module Jwt = Kirin_oauth.Jwt -->
```ocaml
(* Before *)
let me req = Kirin.text (Option.get (Middleware.get_user_id req))

let protected = Middleware.jwt ~secret
let admin = Middleware.require_role ~role_claim:"role" ~required_roles:[ "admin" ]

let routes =
  [ Kirin.get "/api/me" (protected me);
    Kirin.post "/api/users" (protected (admin add_user)) ]

(* After *)
type role = Member | Admin
type caller = { user_id : string; role : role }

let caller =
  let schema =
    Kirin.Schema.(
      obj
        (let+ user_id = field "sub" (string ~min_length:1 ())
         and+ role = field "role" (enum [ ("member", Member); ("admin", Admin) ]) in
         { user_id; role }))
  in
  Auth.bearer (fun token ->
    Jwt.verify [ key ] ~issuer ~audience schema token
    |> Result.map_error (fun error ->
         Kirin.Logger.info "A token was refused: %s" (Jwt.error_message error);
         Auth.Unknown))

let admin = Auth.only (fun { role; _ } -> role = Admin) caller
let me { user_id; _ } _req = Kirin.text user_id

let routes =
  [ Kirin.get "/api/me" (Auth.require caller me);
    Kirin.post "/api/users" (Auth.require admin add_user) ]
```

### `Jwt.sign` and `Jwt.verify` take the place of `encode` and `decode`

`verify` has to be told what to accept: the keys, the issuer and the audience (#168).
A `Kirin.Schema` reads the claims, so a token without a user is an error and not the
user `""`. An error is a closed variant; `Jwt.error_message` makes a line for the log.

`verify` refuses what `decode` accepted:

- a token without `exp`, unless `~require_exp:false` is given;
- a token without `iss` or `aud`, or with others than the ones asked for;
- a claim that is there twice;
- a header with `crit`;
- `exp` or `nbf` that is not a number. Before, a token with
  `"exp": "1767225600"` never expired (#116).

A key has to be as long as the hash (RFC 7518, 3.2): 32 bytes for HS256, 48 for HS384
and 64 for HS512. `Jwt.hs256`, `hs384` and `hs512` raise `Invalid_argument` for a
shorter one. Whoever has a token can try out short keys until one fits.

`exp` and `nbf` have a leeway of 60 seconds, because clocks differ. `~leeway:0` is as
before.

`decode_unsafe`, `get_claim`, `subject`, `is_expired`, `time_to_expiry` and the
functions for base64url are gone.

#### Migration

<!-- with module Jwt = Kirin_oauth.Jwt type user = { id : string } -->
```ocaml
(* Before *)
let token user =
  Jwt.encode ~secret ~sub:user.id ~exp:(Unix.time () +. 3600.) ~payload:(`Assoc []) ()

let user_of token =
  match Jwt.decode ~secret token with
  | Ok { claims = { sub; _ }; _ } -> sub
  | Error _ -> None

(* After *)
let key = Jwt.hs256 (Sys.getenv "JWT_KEY")
let issuer = "https://example.com" and audience = "https://api.example.com"
let token user = Jwt.sign key ~issuer ~audience ~valid_for:3600 [ ("sub", `String user.id) ]

let user_of token =
  Jwt.verify [ key ] ~issuer ~audience Kirin.Schema.(obj (field "sub" (string ()))) token
  |> Result.to_option
```

### `Oauth2.start` and `Oauth2.finish` are the whole login

Kirin 2 sent the browser to the provider and left the rest to the application.
`Oauth2.finish` exchanges the code, checks the `id_token`, asks who the user is, and
gives an `identity` (#168). It needs an HTTP client, which is a function that sends a
request: `docs/API.md` has it for the package `kirin-client`. `Oauth2.refresh` gets new
tokens.

- `Oauth2.google`, `github`, `discord`, `microsoft`, `openid` and `custom` make a
  provider, in the place of `Oauth2.Provider`.
- Kirin makes and checks `state`, `nonce` and the PKCE verifier itself. A callback
  counts once (#136). `generate_state`, `verify_state`, `login_handler`,
  `authorization_url`, `exchange_code_params` and the functions like them are gone.
- `identity.email` says whether the address is verified. If it is not, anybody can
  have entered it, so do not look for a user by it.
- `identity.issuer` and `identity.subject` name the account. For Google, GitHub and
  Discord, `subject` is the `id` that `user_info` had. For Microsoft it is another
  text: the `id` of Microsoft Graph is the claim `oid`, which is in
  `identity.claims`.

The cookie of a login is `__Host-oauth-<provider>` and `Secure`. For development, it
is neither when the `redirect_uri` starts with `http://`. A login that is under way
during the update ends with `Not_started`.

#### Migration

<!-- with
open Kirin_auth
module Oauth2 = Kirin_oauth.Oauth2
type login = { user_id : string } -->
```ocaml
(* Before *)
let google =
  Oauth2.Provider.google ~client_id ~client_secret
    ~redirect_uri:"https://app.example.com/login/done"

let log_in req = Oauth2.login_handler google () req

let logged_in req =
  if Oauth2.verify_state req (Kirin.query "state" req) then
    (* exchange the code, and ask for the user *)
    finish_login req
  else Kirin.redirect "/login"

(* After *)
let google =
  Oauth2.google
    { id = client_id; secret = client_secret;
      redirect_uri = "https://app.example.com/login/done" }

let log_in _req = Oauth2.start google

let logged_in ~http req =
  Oauth2.finish ~http google req (function
    | Ok { identity; _ } ->
      Session.start sessions req { user_id = find_or_add_user identity }
        (Kirin.redirect "/account")
    | Error (Denied | Not_started) -> Kirin.redirect "/login"
    | Error error ->
      Kirin.Logger.error "Login with Google: %s" (Oauth2.error_message error);
      Kirin.problem `Bad_gateway ~detail:"Google does not answer. Please try again later.")
```

### Password hashes are computed on a pool

`Password.hash` and `Password.verify` take `~pool`, an
`Eio.Executor_pool.t`. `verify` returns a result: `Ok` with the answer, or an
error when the stored hash is damaged or asks for more than
`Password.max_iterations` (#162).

New hashes are stored as `$pbkdf2-sha256$i=600000,l=32$salt$hash`, with 116
characters. The old format had 151, so an existing column is wide enough.
`verify` reads both formats. `needs_rehash` is `true` for the old one, so an
app that checks it at every login replaces the old hashes over time. Kirin 2
does not read the new format: after a rollback, a user whose hash was
replaced cannot log in.

`Password.pbkdf2` returns other bytes than before for the same input, because
it did not follow RFC 8018 (#137). An app that made keys with it, and not only
passwords, needs a copy of the old function to read what those keys protect.

The helpers `salt_length`, `hash_length`, `generate_salt`, `bytes_to_hex`,
`hex_to_bytes`, `constant_time_compare` and `hash_result` are gone. For random
bytes there is `Kirin.Secure_random`, for the comparison `Kirin.Secret.equal`.

#### Migration

An app that uses `Kirin.start` has no pool to pass. It starts Eio itself and
serves with `Kirin.run`, which serves from one domain.
[docs/API.md](./docs/API.md#passwords) shows how to serve from several, as
`Kirin.start` does. `Kirin.run` listens on port 8000; another port goes into
`~config`:

<!-- with module Password = Kirin_auth.Password type user = { password_hash : string } -->
```ocaml
(* Before *)
let () = Kirin.start ~port:3000 routes

let log_in user password =
  if Password.verify password user.password_hash then welcome user
  else wrong_password ()

(* After *)
let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let pool =
    Eio.Executor_pool.create ~sw ~domain_count:2 (Eio.Stdenv.domain_mgr env)
  in
  Kirin.run ~config:{ Kirin.default_config with port = 3000 } ~sw ~env (routes ~pool)

let log_in ~pool user password =
  match Password.verify ~pool password user.password_hash with
  | Ok true ->
    if Password.needs_rehash user.password_hash then
      save_password_hash user (Password.hash ~pool password);
    welcome user
  | Ok false -> wrong_password ()
  | Error (`Malformed_hash | `Too_many_iterations _) -> ask_for_a_new_password user
```

### `Sse.event` is a private record

`Sse.event` is now declared `private` (#126). Code can still read its
fields and match on it. Code that builds an event with record syntax, or
copies one with `{ e with ... }`, no longer compiles.

Build events with `data`, `event`, `with_id` and `with_retry`. `event` and
`with_id` raise `Invalid_argument` when the type or id contains CR or LF. A
line break there would add lines to the SSE stream. `with_id` also refuses NUL,
and `with_retry` a negative time: browsers ignore both.

#### Migration

```ocaml
(* Before *)
let e = { Kirin.Sse.event = Some "tick"; data = "1"; id = Some "42"; retry = None }
let next = { e with id = Some "43" }

(* After *)
let e = Kirin.Sse.event "tick" "1" |> Kirin.Sse.with_id "42"
let next = Kirin.Sse.with_id "43" e
```

### `Hub` takes the place of `Sse.Broadcaster`

(#161)

`Sse.Broadcaster` kept a queue for each client. `Sse.handler` never removed the
one of a client that had left, and a full queue made `broadcast` wait for ever.
A `Hub` keeps the last messages once, and a client is a position in them.

| Before | Now |
|---|---|
| `Sse.Broadcaster.create ()` | `Hub.create ()` |
| `Sse.Broadcaster.broadcast b event` | `Hub.publish hub event`; a hub can also carry a type of your own |
| `Sse.handler b req`, `Kirin.sse_handler b req` | `Sse.follow hub req ~snapshot ~event:Option.some` |
| `Sse.Broadcaster.subscribe`, `unsubscribe` | `Hub.subscribe`; there is nothing to end |
| `Sse.response stream`, `Kirin.sse_stream_response stream` | `Sse.stream (fun send -> while true do send (Eio.Stream.take stream) done)` |
| `Sse.response_legacy events`, `Kirin.sse_response events` | `Sse.stream (fun send -> List.iter send events)` |
| `Sse.event_typed ~event_type data` | `Sse.event event_type data` |
| `Kirin.sse_data`, `sse_event`, `sse_with_id`, `sse_with_retry`, `sse_encode`, `sse_last_id` | `Kirin.Sse.data`, `event`, `with_id`, `with_retry`, `encode`, `last_event_id` |
| `Sse.ping`, `Kirin.sse_ping` | sent by itself after 15 quiet seconds, see `?heartbeat` |
| `Kirin.sse`, `Sse.middleware` | delete the call: it did nothing |

`~snapshot` gives the events that say how things are now. A new client gets them,
and one that has missed too much. With `~snapshot:(fun () -> [])` a client is not
told that it has missed something.

A server that stops ends the streams of `Sse.follow` by itself, but not those of
`Sse.stream`: it waits for them as for any other request. One that has no end, such
as the one with `Eio.Stream.take` above, has to look itself:

```ocaml
let events stream req =
  Kirin.Sse.stream (fun send ->
    Eio.Fiber.first
      (fun () -> Eio.Promise.await (Kirin.Request.stopping req))
      (fun () -> while true do send (Eio.Stream.take stream) done))
```

### MCP is a library on top of Kirin, and only a server

`Kirin.Mcp` is gone, and `Kirin_mcp` is another interface (#167). Add `kirin.mcp`
to the `libraries` of your dune file.

A server is now a value with everything it has, instead of one that `add_tool`
changes. The input of a tool is declared once, and the tool gets it decoded. Who
may call has to be said: `Mcp.anyone`, or a function from the request to the
caller.

```ocaml
(* Before *)
let server = Kirin.Mcp.create_server ~name:"example" ~version:"1.0.0" ()

let () =
  Kirin.Mcp.add_tool_sync server ~name:"greet" ~description:"Greets a person"
    ~schema:(Kirin.Mcp.Schema.object_ [ ("name", Kirin.Mcp.Schema.string ()) ] ~required:[ "name" ])
    ~handler:(fun params ->
      let name = Yojson.Safe.Util.(params |> member "name" |> to_string) in
      `String ("Hello, " ^ name))
    ()

let routes ~sw ~clock = Kirin.Mcp.routes ~ctx:{ Kirin_mcp.Server.sw; clock } server

(* After *)
module Mcp = Kirin_mcp

let greet =
  Mcp.tool "greet" ~description:"Greets a person"
    Kirin.Schema.(field "name" (string ()))
    (fun _ name -> Ok [ Mcp.text ("Hello, " ^ name) ])

let server = Mcp.server ~name:"example" ~version:"1.0.0" [ greet ]
let routes = Mcp.routes server ~access:Mcp.anyone
```

| Before | Now |
|---|---|
| `add_tool_sync`, `add_tool` | `Mcp.tool`; `Mcp.structured_tool` for a result that is JSON |
| `~schema` with a JSON Schema that is made elsewhere, `tool_of_json_handler` | `Mcp.json_tool`, which gets the arguments as JSON |
| `~annotations` | `~read_only`, `~destructive`, `~idempotent`, `~open_world` |
| `~icon` | gone |
| `add_tool` while the server runs | `Mcp.server_for`, which chooses a server for each request |
| a tool that raises to say what is wrong | `Error "..."`, which the model can read; what a tool raises goes to the log only |
| the `ctx` with a switch and a clock | not needed: a tool runs in a fiber of its own, and is cancelled when the client leaves |
| `add_resource`, `add_prompt` | `Mcp.resource`, `Mcp.template`, `Mcp.prompt`; the arguments of a prompt are declared like the input of a tool |
| `routes ~prefix:"/ai"` | `routes ~path:"/ai"` |
| CORS for every site | pages from `localhost` only, see `~origins` of `Mcp.routes` |
| `Client`, `create_http_client` | gone; Kirin has no MCP client |
| `Tasks`, `Governance`, `Logging`, `create_server ~log_level ~log_handler` | gone; they changed nothing |
| `session_header`, `is_initialize_request`, `validate_session`, `with_session_header` | gone; `Mcp.routes` does what they were for |
| `Jsonrpc`, `Protocol`, `Schema`, `Transport`, `Session`, `Server`, `version` | gone; nothing of the protocol is in the interface |

A client has to ask with `Content-Type: application/json`, and gets a 405 for a
`GET` and for a `DELETE`. In the older revisions it begins with `initialize`, and
names the revision that it has got as an answer in the header
`MCP-Protocol-Version` of every request after that.

### `Time_compat.sleep` needs an event loop

`Kirin.Time_compat.sleep` was `Unix.sleepf` when no clock was set, and stopped every
fiber of the domain (#167). Now it suspends only the fiber. In a program without the
event loop of Eio it raises `Effect.Unhandled`: call `Unix.sleepf` there.

### `Time_compat.timed` and `timed_ms` are gone

They took the difference of two times of the day (#204). When the clock of the computer was
set in between, that was no duration. The library `mtime` has a clock that nobody sets:

```ocaml
(* Before *)
let rows, milliseconds = Kirin.Time_compat.timed_ms (fun () -> load_rows db)

(* After *)
let start = Mtime_clock.counter ()
let rows = load_rows db
let milliseconds = Mtime.Span.to_float_ns (Mtime_clock.count start) /. 1e6
```

### `Jobs`, `Parallel`, `Backpressure` and `Sync` are gone

Eio and other parts of Kirin do what they did (#178). `Kirin.Schedule` is new, for work that
is done again and again. The code for the rest is in
[API.md](docs/API.md#background-work), and the tests of Kirin run it.

**`Jobs`** kept its queue in memory, so the jobs in it were lost whenever the program
ended.

| Before | Now |
|---|---|
| `Jobs.submit` in a handler | `Kirin.Request.background`. A server that stops waits for it. |
| `~workers` | an `Eio.Semaphore` |
| `Jobs.submit` every few minutes | `Kirin.Schedule` |
| `Jobs.submit_and_wait`, `run_once`, `run_sync` | a call of the function |
| `~max_retries`, `Jobs.status`, `Jobs.cancel` | a row in the database, see [Work That Must Not Get Lost](docs/API.md#work-that-must-not-get-lost) |

```ocaml
(* Before *)
let mails = Kirin.Jobs.create ~sw ~clock ~workers:10 ()

let sign_up req =
  let user = create_user req in
  ignore (Kirin.Jobs.submit mails (fun () -> send_welcome_mail user));
  Kirin.redirect "/welcome"

(* After *)
let mails = Eio.Semaphore.make 10

let sign_up req =
  let user = create_user req in
  Kirin.Request.background req (fun () ->
    Eio.Semaphore.acquire mails;
    Fun.protect (fun () -> send_welcome_mail user)
      ~finally:(fun () -> Eio.Semaphore.release mails));
  Kirin.redirect "/welcome"
```

**`Parallel`** stopped the other requests of its core until all of the work was done, and
its functions could not use Eio.

| Before | Now |
|---|---|
| `Parallel.map ~domains:4 fn items` | `Eio.Fiber.List.map ~max_fibers:4 (fun item -> Eio.Domain_manager.run domain_mgr (fun () -> fn item)) items` |
| `Parallel.iter`, `filter` | `Eio.Fiber.List.iter`, `filter`, in the same way |
| `Parallel.reduce` | the same `map` over parts of the list, and `List.fold_left` over the results |
| `Parallel.both`, `triple`, `all` | `Eio.Fiber.pair`, `Eio.Fiber.List.map`, with `Eio.Domain_manager.run` only for what computes |
| `Parallel.race` | `Eio.Fiber.any` |
| `Parallel.Pool` | `Eio.Executor_pool` |
| `Parallel.recommended_domains` | `Domain.recommended_domain_count` |

`Eio.Domain_manager.run` starts a domain each time, as `Parallel` did, so give it a part of
the list and not one small item.

**`Backpressure`**

| Before | Now |
|---|---|
| `Buffer`, `Channel` | `Eio.Stream.create`, `add` and `take` |
| `Channel.close` | a stream of options, with `None` as the end |
| `Drop_oldest` | `Kirin.Hub.create ~keep`. Whoever reads too slowly learns how many it has missed. |
| `RateLimiter.try_acquire` | `Kirin.Ratelimit.take` |
| `RateLimiter.acquire` | the same, and a sleep for the seconds in its `Error` |
| `Window`, `with_backpressure` | nothing: a streamed response waits for its client itself |

**`Sync`** passed requests on to two functions of the application, and counted the changes
since the program had started. Clients compared that number with the one of the database, so
after a restart they were told nothing for a long time. A route for the changes of a client
and one for what is new are ordinary handlers with `Kirin_db.transaction`, and a hub says that
there is something new:

```ocaml
let changes : unit Kirin.Hub.t = Kirin.Hub.create ()

let push db req =
  match Kirin_db.transaction db (apply_mutations (Kirin.body req)) with
  | Ok () ->
    Kirin.Hub.publish changes ();
    Kirin.empty `No_content
  | Error error -> Kirin.problem `Service_unavailable ~detail:(Kirin_db.public_message error)

let poke req =
  let something_new = Kirin.Sse.event "poke" "" in
  Kirin.Sse.follow changes req
    ~snapshot:(fun () -> [ something_new ])
    ~event:(fun () -> Some something_new)
```

### `Pool` lives in a switch, and `use` returns a `result`

`Pool.create` takes the switch in which the pool lives, the monotonic clock, and
one function that opens a connection (#165). `Pool.use` returns a `result` with a
typed error instead of raising `Pool_error`.

- There is no `~destroy`. `connect ~sw` ties the connection to the switch it
  gets, and the pool ends that switch to close the connection.
- When the function given to `use` raises, or its fiber is cancelled, the
  connection is closed. Before, it went back to the pool, and the next
  borrower could read the answer to someone else's request.
- `min_size` connections are opened at once and `idle_timeout` closes idle
  ones, without a call. When the switch ends the pool closes, and `use`
  returns `Error Closed`.
- `~validate` is now `~check`, and `~max_wait_time` is now `~acquire_timeout`.
  `min_size` is 0 by default instead of 1.
- The fields of `stats` are `idle`, `lent`, `opening` and `waiting`. They replace
  `idle_connections`, `active_connections` and `waiting_requests`;
  `total_connections` was the sum of the first two. `total_acquisitions`,
  `total_timeouts` and `total_errors` are gone: count what `use` returns.

Removed: `acquire`, `release`, `use_pooled` and the `pooled` record (borrow
with `use`); `init`, `ensure_minimum`, `cleanup_idle`, `validate_all` and
`shutdown` (the pool does this by itself); `health_check_interval`, which
nothing read; `config` and `default_config`; `size`, `idle_count`,
`active_count` and `has_available` (use `stats`); `connection_info`;
`Pool_error` and `error_to_string` (use `error` and `pp_error`).

#### Migration

<!-- with
module Client : sig
  type t
  val connect : string -> t
  val close : t -> unit
  val is_alive : t -> bool
  val fetch_status : t -> string
end -->
```ocaml
(* Before *)
let pool =
  Kirin.Pool.create ~max_size:20 ~max_wait_time:5.0
    ~create:(fun () -> Client.connect address)
    ~destroy:Client.close
    ~validate:Client.is_alive
    ()

let handler _req =
  match Kirin.Pool.use pool Client.fetch_status with
  | status -> Kirin.text status
  | exception Kirin.Pool.Pool_error error ->
    Kirin.Response.make ~status:`Service_unavailable
      (`String (Kirin.Pool.error_to_string error))

(* After: create the pool in the main function and pass it to the handler *)
let connect address ~sw =
  match Client.connect address with
  | client -> Eio.Switch.on_release sw (fun () -> Client.close client); Ok client
  | exception (Eio.Io _ as error) -> Error error

let handler pool _req =
  match Kirin.Pool.use pool Client.fetch_status with
  | Ok status -> Kirin.text status
  | Error (Kirin.Pool.Timeout | Kirin.Pool.Closed | Kirin.Pool.Connect _) ->
    Kirin.problem `Service_unavailable ~detail:"Try again later"

let pool =
  Kirin.Pool.create ~sw ~clock:(Eio.Stdenv.mono_clock env) ~max_size:20
    ~acquire_timeout:5.0 ~check:Client.is_alive (connect address)
```

### `Db.connect` returns a database with its own connections

`Db.connect` returns a `Db.t`, which replaces the Caqti pool that `with_pool`
handed out (#165). `use`, `transaction` and `health_check` take it.

- `~env` is what `Eio_main.run` gives, without `(env :> Caqti_eio.stdenv)`. Kirin
  needs its `domain_mgr` too, because it opens PostgreSQL connections in a domain
  of its own.
- `Db.error` is ``[ Caqti_error.t | `Pool_timeout | `Pool_closed ]``. Before, its
  constructors held only a text. `Caqti_error.cause` tells a unique violation
  from other errors. The function given to `use` and `transaction` may return
  errors of its own next to these. If its type is written down as
  `(_, Caqti_error.t) result`, write `(_, [> Caqti_error.t ]) result`.
- `idle_timeout` and `connect_timeout` in the config are a `float` instead of a
  `float option`, and `infinity` takes the place of `None`. `connect_timeout` is 5
  seconds by default instead of 30.
- One statement may run for 15 seconds and a caller waits 10 seconds for a free
  connection, unless the config says otherwise. Before, there was no limit.
  `C.set_statement_timeout` changes the limit for the rest of a transaction or
  of `use`.
- A request that contains `BEGIN`, `COMMIT` or `ROLLBACK`, a savepoint without a
  transaction, or several statements returns an error, and nothing is sent. Use
  `transaction`, and one request for each statement.
- `connect` refuses an address in which a part of the password would be read as a
  host, a port or a path. Percent-encode the special characters, and also an `@`
  in a parameter.
- `safe_uri` leaves the parameters out too.
- `transaction` rolls back after an exception and after a cancellation too. In
  it, `start`, `commit` and `rollback` of the connection raise
  `Invalid_argument`. A transaction on SQLite takes the write lock when it
  starts.
- `C.fold_s` and `C.iter_s` read all rows before they call the function.
- OCaml cannot fork a process that has started a domain, and `connect` starts one
  for PostgreSQL. An app that connects before `Cluster.start` does that in every
  worker instead.

Removed: `with_pool`, `pool` and `pool_config` (use `connect`, `t` and `config`);
the old `connect`, which opened one connection without a pool (call
`Caqti_eio_unix.connect`); `parse_uri` (call `Uri.of_string`); `scheme_of_uri`
(call `Db.server`, or `Uri.scheme`); the constructors
`Connection_failed`, `Query_failed`, `Transaction_failed`, `Pool_exhausted`,
`Timeout` and `Invalid_uri`.

`kirin-db` needs `caqti` and `caqti-eio` 2.2.4 or later, and below 3.0.

#### Migration

```ocaml
(* Before *)
let show_user pool id =
  match Kirin.Db.use pool (fun (module C) -> C.find_opt user_name id) with
  | Ok (Some name) -> Kirin.text name
  | Ok None -> Kirin.not_found ()
  | Error error -> Kirin.server_error ~body:(Kirin.Db.error_to_string error) ()

let main env sw =
  let config = { Kirin.Db.default_config with max_size = 20; connect_timeout = Some 5.0 } in
  Kirin.Db.with_pool ~config ~sw ~env uri (fun pool -> serve pool)

(* After *)
let show_user db id =
  match Kirin_db.use db (fun (module C) -> C.find_opt user_name id) with
  | Ok (Some name) -> Kirin.text name
  | Ok None -> Kirin.not_found ()
  | Error error ->
    Kirin.Logger.error "show_user: %s" (Kirin_db.error_to_string error);
    Kirin.server_error ~detail:(Kirin_db.public_message error) ()

let main env sw =
  let config = { Kirin_db.default_config with max_size = 20 } in
  Result.map serve (Kirin_db.connect ~config ~sw ~env uri)
```

A function for `transaction` returns the errors of its statements as they are:

```ocaml
(* Before *)
let rename pool id name =
  let query_failed error = Kirin.Db.Query_failed (Caqti_error.show error) in
  Kirin.Db.transaction pool (fun (module C) ->
    match C.exec rename_user (name, id) with
    | Error error -> Error (query_failed error)
    | Ok () -> Result.map_error query_failed (C.exec log_change id))

(* After *)
let rename db id name =
  Kirin_db.transaction db (fun (module C) ->
    match C.exec rename_user (name, id) with
    | Error error -> Error error
    | Ok () -> C.exec log_change id)
```

The workers of a cluster can all migrate when they start. One of them does it, and
the others wait:

```ocaml
(* Before *)
let start () =
  migrate ();
  Kirin.Cluster.start serve

(* After *)
let start () =
  Kirin.Cluster.start (fun () ->
    migrate ();
    serve ())
```

### `Migrate` runs a migration in a transaction, and `up` and `down` return a `result`

`up`, `down` and `status` take a `Db.t` and no `~scheme` (#165). `up` and `down`
return the versions that they applied or rolled back, or a `failure` with the
versions that were finished before the error.

- A script and its record are one transaction. A script that contains `BEGIN`,
  `COMMIT` or `ROLLBACK` is refused.
- On SQLite, `VACUUM`, `PRAGMA journal_mode = ...` and `PRAGMA foreign_keys = ...`
  are refused too, because they do not work in a transaction. Send them with
  `Db.use`. The documentation of `Migrate.migration` shows how to replace a table
  that others refer to.
- Every statement of a script runs. **On SQLite with Caqti older than 2.3,
  kirin 2 ran only the second one of several statements, and recorded the
  migration as applied.** Look at the databases that ran such scripts for what
  the other statements should have made, and add a migration for what is
  missing. On PostgreSQL kirin 2 ran all of them, but returned an error and did
  not record the migration, so the next `up` runs it again and fails on the
  tables that are there. `Migrate.mark_applied` records such a migration.
- `up` and `down` return an error if an applied script has changed, if the
  database has a version that is not in the list, and if the list has a version
  twice. Before, `up` reported success. A server of the old release that starts
  after the new one has migrated gets `Newer_version`, and may go on.
- `status` also lists versions of the database that are not in the list. Its
  `state` is `Pending` where `applied` was `false`. Where it was `true`, it is
  `Applied applied_at`, or `Changed applied_at` in place of
  `checksum_match = false`.

The table `_kirin_migrations` and the checksums stay as they were. In a new
table on PostgreSQL, `version` is a `BIGINT`.

`type migration` is private and has a new field. Build it with `migration` or
`migration_with_checksum`.

Removed: `migration_status` (now `status`); `migration_result` and `pp_result`
(now `failure` and `failure_to_string`); `get_create_table_sql`, `ensure_table`,
`get_applied`, `record_migration`, `remove_migration_record`, `apply_one` and
`rollback_one`, each of which was one step of `up` or `down` without the
transaction and the lock around it.

#### Migration

```ocaml
(* Before *)
let migrate pool uri =
  match Kirin.Migrate.up pool migrations ~scheme:(Kirin.Db.scheme_of_uri uri) with
  | Kirin.Migrate.Success { applied; _ } -> Kirin.Logger.info "%d applied" applied
  | (Partial _ | Error _) as result -> failwith (Kirin.Migrate.pp_result result)

let undo_two pool uri =
  Kirin.Migrate.down pool migrations ~scheme:(Kirin.Db.scheme_of_uri uri) ~steps:2 ()

(* After *)
let migrate db =
  match Kirin_db.Migrate.up db migrations with
  | Ok versions -> Kirin.Logger.info "%d applied" (List.length versions)
  | Error failure -> failwith (Kirin_db.Migrate.failure_to_string failure)

let undo_two db = Kirin_db.Migrate.down db migrations (Kirin_db.Migrate.Last 2)
```

If `up` returns `Changed_script` for a script whose text changed without a
different effect, give the recorded checksum, which is in the table:

```ocaml
let create_users =
  Kirin_db.Migrate.migration_with_checksum ~version:1 ~name:"create_users"
    ~up:"CREATE TABLE users (id INTEGER PRIMARY KEY) -- the accounts"
    ~down:"DROP TABLE users" ~checksum:"3499613a544f76f9dd4a717c6e6ea122"
```

### `Db_events` is gone

`Db_events.create` and `subscribe` never connected to a database (#165). They
made up a notification every five seconds. `notify` is a statement that you can
send yourself.

#### Migration

```ocaml
(* Before *)
let tell pool id = Kirin.Db_events.notify pool "orders" (string_of_int id)

(* After. It returns a number, because Caqti cannot read what pg_notify returns. *)
let notify =
  Kirin_db.find_req Kirin_db.Type.(t2 string string) Kirin_db.Type.int
    "SELECT 1 FROM pg_notify(?, ?)"

let tell db id =
  Kirin_db.use db (fun (module C) -> C.find notify ("orders", string_of_int id))
```

### `Cluster.start` stops its workers, and gives up after repeated fast crashes

- SIGTERM and SIGINT stop the whole cluster (#166): each worker gets a SIGTERM, and
  a SIGKILL if it is still there after `grace` seconds (default 15). That has to be
  more than the `notice`, `grace` and `cleanup` of the workers together. Then `start`
  returns. Before, these signals ended only the first process, and the workers
  went on and kept the port.
- `start` raises `Crash_loop { worker; crashes }` when one worker ends
  `max_consecutive_crashes` times in a row (default 10), each time within
  `min_restart_interval` seconds of its start (default 1.0) (#119). Any end
  counts, including an entry point that returns. The other workers are stopped
  first. Before, a worker that died at once was started again at once, forever.
- `start` raises `Invalid_argument` when `workers < 0`. Before, a negative count
  meant one worker per CPU, as `0` still does.
- A worker whose entry point raises ends with the status 1. Before, it was 0.

A deployment that relied on endless restarts during a short outage, such as a
database that is down for a minute, now ends. The process supervisor (systemd,
Kubernetes) must start it again, or the caller must raise the limits.

Removed: `spawn_worker`, `create_socket` and the types `t` and `worker`, which were
parts of `start` (#166).

#### Migration

```ocaml
(* Before *)
let () = Kirin.Cluster.start ~workers:4 (fun () -> Kirin.start routes)

(* After: the workers share the port. Allow a longer crash loop as well, and exit
   with an error when it gives up. *)
let serve () = Kirin.start ~config:{ Kirin.default_config with reuse_port = true } routes

let () =
  try
    Kirin.Cluster.start ~workers:4 ~min_restart_interval:2.0
      ~max_consecutive_crashes:30 serve
  with Kirin.Cluster.Crash_loop { worker; crashes } ->
    prerr_endline (Printf.sprintf "worker %d crashed %d times in a row" worker crashes);
    exit 1
```

### Header values with CR, LF or NUL raise `Invalid_argument`

Functions that put a caller's string into a response header now raise
`Invalid_argument` when the string contains CR, LF or NUL (#109, #118):

- `Response.make`, `set_header`, `add_header`, `data`, `redirect` and `stream`
- `Cookie.make`, for the name, `path` and `domain`
- `Static.file`, for `content_type`

Before, such a byte ended the header line, and the rest of the value
went out as another header. The server also checks every response with
`Response.unsafe_header_name`. When a handler sets such a header on the
response record directly, the server logs it and sends 500 instead.

A handler that copies request data, such as a query parameter or a file
name, into a header must check it first.

#### Migration

```ocaml
(* Before: a line break in [name] added a second header *)
let tag name resp = Kirin.Response.with_header "X-User" name resp

(* After: set_header raises Invalid_argument on CR, LF or NUL *)
let has_line_break s = String.exists (fun c -> c = '\r' || c = '\n' || c = '\000') s

let tag name resp =
  if has_line_break name then Kirin.Response.bad_request ()
  else Kirin.Response.set_header "X-User" name resp
```

### `Kirin.static` takes files that were loaded before

`Static.load` reads a directory when the program starts, and `Static.live` looks at
the disk for each request, as `Kirin.static` did (#170). `Kirin.static` takes what
they return.

What a client gets is different too:

- A file has an ETag and `Cache-Control: no-cache`, so a browser asks each time, and
  gets a 304 while the file is the same. Before, there was neither, and it got the
  whole file again. With the URLs of `Static.url` it does not ask for a year.
- Only GET and HEAD get a file. Other methods go on to the next handler.
- Names that start with a dot, such as `.env`, are not shown. Name the exceptions
  with `~hidden:[ ".well-known" ]`.
- `/docs/` is `docs/index.html`, and `/docs` leads there. Both were a 404.
- A link that leads out of the directory is not followed (#107).
- Scripts are `text/javascript`, not `application/javascript` (RFC 9239), and `.woff`
  is `font/woff`.
- Every file has `X-Content-Type-Options: nosniff`. So a file whose name does not say
  that it is a script or a style sheet does not work as one any more.

#### Migration

```ocaml
(* Before *)
let app = Kirin.static "/static" ~dir:"public" routes

(* After *)
let files = Kirin.Static.load_exn ~at:"/static" "public"
let app = Kirin.static files routes

(* Before: public/uploads is a link to /var/lib/app/uploads, where files come and go *)
let app = Kirin.static "/static" ~dir:"public" routes

(* After: as downloads, because a page among them could run scripts as a page of this
   site. Pictures still show in the pages that name them. *)
let uploads = Kirin.Static.live ~at:"/static/uploads" "/var/lib/app/uploads"

let upload req =
  Kirin.Static.middleware uploads (fun _ -> Kirin.not_found ()) req
  |> Kirin.attachment "upload"

let app =
  Kirin.static files @@ Kirin.router (Kirin.get "/static/uploads/*" upload :: other_routes)
```

| Before | After |
|---|---|
| `Static.static` | `Static.middleware` |
| `Static.get_mime_type path`, `Stream.mime_of_filename path` | `Media_type.(of_name default) path` |
| `Static.mime_of_ext ".css"` | `Media_type.(of_name default) "a.css"` |
| `Static.is_safe_path`, `Static.resolve_under` | `Static.live`, which never leaves its directory |

### The module `Stream` is gone

Streams are in `Response`, files in `Static`, and the body of a request goes to a file
with a function of Eio (#170).

| Before | After |
|---|---|
| `Kirin.stream ~headers write`, `Stream.response ~headers write` | `Kirin.stream ~headers write`, with the headers as a list of pairs |
| `Stream.flow_response write` | `Response.stream_flow write` |
| `Kirin.stream_file_inline path`, `Stream.file_inline path` | `Kirin.file path req` |
| `Kirin.stream_file ~filename path`, `Stream.file_response ~filename path` | `Kirin.file path req \|> Kirin.attachment filename` |
| `Kirin.save_upload`, `Stream.save_upload_with_progress` | `Eio.Flow.copy (Request.body_source req) file` |
| `Kirin.read_chunks`, `Stream.read_with_progress` | `Eio.Flow.single_read (Request.body_source req) buffer` |
| `Stream.of_lines lines` | `fun send -> List.iter (fun line -> send (line ^ "\n")) lines` |
| `Stream.of_seq seq` | `fun send -> Seq.iter send seq` |
| `Stream.of_json_array items to_json` | ``Kirin.json (`List (List.map to_json items))``, or a function that sends one item after the other |
| `Stream.with_header`, `Stream.status`, `Stream.headers` | The same functions of `Response` |
| `Stream.with_content_type value` | `Response.set_header "content-type" value` |
| `Stream.is_streaming response` | A `match` on `Response.body response` |
| `Stream.mime_types` | `Media_type.default` |
| `Stream.progress_callback`, `Stream.stderr_progress`, `Stream.silent_progress` | The function that sends or reads can count |
| `Stream.default_chunk_size`, `Stream.max_chunk_size`, `~chunk_size` | Delete the argument. A file is sent in blocks of 64 KiB. |
| `Stream.write_to_buffer`, `Stream.to_response`, `Stream.encode_chunk`, `Stream.final_chunk` | Delete the call. The first two did nothing, and the server frames every body. |
| `Stream.producer`, `Stream.yielder` | `(string -> unit) -> unit`, `string -> unit` |

`Kirin.file` needs the request, because the answer depends on it: a client that has the
file gets a 304, and one that asks for a part gets a 206.

#### Migration

```ocaml
(* Before *)
let report _req = Kirin.stream_file ~filename:"report.pdf" "/srv/report.pdf"

(* After *)
let report req = Kirin.file "/srv/report.pdf" req |> Kirin.attachment "report.pdf"

(* Before: the whole body was in memory, and it could have 10 MiB *)
let save req path = Kirin.save_upload ~request:req ~dest_path:path ()

(* After: [fs] is [Eio.Stdenv.fs env] *)
let save fs req path =
  Kirin.Request.set_body_limit 100_000_000 req;
  Eio.Path.with_open_out ~create:(`Exclusive 0o600) Eio.Path.(fs / path) (fun file ->
    Eio.Flow.copy (Kirin.Request.body_source req) file)
```

When the client disappears halfway, `Eio.Flow.copy` raises, and the file has the
beginning of the upload. `examples/streaming` deletes it then.

### ETags are checked, and `deflate` is gone

`Etag.t` is private, and `Etag.parse` returns an `option` (#170). `Etag.strong` makes a
tag of a text, and raises `Invalid_argument` when no tag can have it, for example because
of a quotation mark. `Etag.weak` takes the texts of everything that a page is made of,
and the tag has their hash.

`deflate` is two different formats on the wire (RFC 9110, 8.4.1.2). Browsers that take
it take gzip as well.

| Before | After |
|---|---|
| `Etag.Strong "7"`, `Etag.Weak "7"` as an expression | `Etag.strong "7"`, `Etag.weak [ "7"; release ]` |
| `Kirin.generate_etag text`, `Etag.generate ~weak:true text` | `Etag.generate text` |
| `Etag.generate_from_stats ~mtime ~size` | `Kirin.file`, or `Etag.weak` with everything that the page depends on |
| `Etag.parse_if_none_match value` | `Etag.parse_list value` |
| `Etag.matches a b`, with `~weak_comparison:false` | `Etag.equal_weak a b`, `Etag.equal_strong a b` |
| `Etag.any_match tags tag` | `List.exists (Etag.equal_weak tag) tags` |
| `Etag.check_if_match req tag` | `Conditional.respond ~etag:tag req build` |
| `Etag.middleware` | `Kirin.etag` or `Conditional.middleware` |
| `Kirin.compress_gzip`, `Compress.compress_gzip` | `Compress.(encode gzip)` |
| `Compress.algorithm`, `Compress.compress algorithm text`, `Compress.content_encoding_of algorithm` | `Compress.coding`, `Compress.encode coding text`, `Compress.name coding` |
| `Kirin.compress_deflate`, `Compress.compress_deflate` | No replacement |
| `Compress.min_compress_size` | `1024`, the default of `~min_size` |
| `Compress.parse_accept_encoding value` | `Compress.(accepted req [ gzip ])`: the ones of the list that the client takes, the best one first |
| `Compress.skip_compression_for content_type` | `not Media_type.(compresses default content_type)` |

What clients see:

- A compressed page has another ETag than the plain one: it ends in `-gzip`.
- A page whose handler gives it no Content-Type is not compressed any more.
- A 304 has Cache-Control, Vary, Expires and Content-Location of the page. POST, PUT
  and DELETE never get one.
- A compressed page has no `Content-Digest`, `Repr-Digest`, `Digest` and `Content-MD5`: the
  handler made them for other bytes.

#### Migration

<!-- with
module Documents : sig
  type t = { version : string }
  val find : 'db -> string -> t
end -->
```ocaml
(* Before *)
let update db req =
  let document = Documents.find db (Kirin.param "id" req) in
  match Kirin.Etag.check_if_match req (Kirin.Etag.Strong document.version) with
  | `Precondition_failed -> Kirin.empty `Precondition_failed
  | `Ok -> store db document req

(* After *)
let update db req =
  let document = Documents.find db (Kirin.param "id" req) in
  Kirin.Conditional.respond req ~etag:(Kirin.Etag.strong document.version) (fun () ->
    store db document req)
```

### `Cache` computes a value once, and has fewer functions

Of all callers that need a key at the same time, one runs the function that it gave to
`get_or_set`, and the others get its result (#170). So this function must not ask the
same cache for the same key: it would wait for itself.

As before, `get_or_set` keeps whatever the function returns, also an `Error`. Functions
that return a `result`, such as the ones of `Db`, belong into the new
`get_or_set_result`, which keeps an `Ok` only.

| Before | After |
|---|---|
| `Cache.create ~cleanup_interval` | Delete the argument. Nothing read it. |
| `Cache.config`, `Cache.default_config` | The arguments of `Cache.create` |
| `Cache.mem cache key` | `Option.is_some (Cache.get cache key)` |
| `Cache.size cache`, `Cache.hit_rate cache` | `current_size`, `hits` and `misses` of `Cache.stats cache` |
| `Cache.cleanup`, `Cache.keys`, `Cache.iter`, `Cache.fold` | `Cache.remove_if` to remove several entries |
| `Cache.memoize cache ~key_fn f` | `fun x -> Cache.get_or_set cache (key_fn x) (fun () -> f x)` |
| `Cache.make_key [ a; b ]` | The key `(a, b)`. With `make_key`, `[ "a:b" ]` and `[ "a"; "b" ]` were the same. |
| `Cache.StringCache.t`, `Cache.IntCache.t` | `(string, user) Cache.t`, `(int, user) Cache.t` |

`Cache.entry_info` has no replacement.

### `Fs_compat` needs no file system, and raises `Sys_error` in a server too

`set_fs` and `get_fs` are gone (#170, #190). Wherever an event loop runs, each function
works in a thread, and the other fibers go on. That was so only after a call of `set_fs`.
At most 64 calls do so at the same time, and the next ones wait in line. A request that is
cancelled there leaves the line at once. When its function has a thread already, the request
waits until that has come to its end.

In a running server, a missing file raised `Eio.Io`, and in a test `Sys_error` (#170).
Now it is a `Sys_error` with the path and the reason in both. `mkdir_p` raises it too
when there is a file at the path, instead of `Invalid_argument`.

`save` writes a new file, which then takes the place of the old one. Before, it emptied
the old one and filled it again. So

- the program has to be allowed to make files in this directory,
- a file that is mounted into a container by itself cannot be saved: mount its directory,
- a hard link to the old file keeps the old text. A symbolic link stays as it is.

#### Migration

```ocaml
(* Before *)
let () =
  Eio_main.run @@ fun env ->
  Kirin.Fs_compat.set_fs (Eio.Stdenv.fs env);
  match Kirin.Fs_compat.load path with
  | text -> print_string text
  | exception (Eio.Io _ | Sys_error _) -> print_string "nothing"

(* After *)
let () =
  Eio_main.run @@ fun _env ->
  match Kirin.Fs_compat.load path with
  | text -> print_string text
  | exception Sys_error _ -> print_string "nothing"
```

### `Multipart` returns typed errors and has two readers

`Multipart.read` keeps a form in memory, and `Multipart.iter` gives each part
to a function while it arrives. They replace `from_request`, `parse` and
`extract_boundary` (#163). What is wrong with a form is an `Error` that says what
it is; before, some of it was `None`, some was an empty form, and a form that
was cut off was a form without its last part.

#### Migration

```ocaml
(* Before *)
match Kirin.Multipart.from_request req with
| Some form ->
  let title = Kirin.Multipart.field "title" form in
  let document = Kirin.Multipart.file "document" form in
  save title document
| None -> Kirin.bad_request ()

(* After *)
match Kirin.Multipart.read req with
| Ok { fields; files } ->
  let title = List.assoc_opt "title" fields in
  let document = List.assoc_opt "document" files in
  save title document
| Error error ->
  Kirin.text ~status:(Kirin.Multipart.status error) (Kirin.Multipart.error_message error)
```

| Before | After |
|---|---|
| `from_request ~max_parts:5000 req` | `read ~limits:{ default_limits with max_parts = 5000 } req` |
| `fields form`, `field "a" form` | `form.fields`, `List.assoc_opt "a" form.fields` |
| `files form`, `file "a" form` | `form.files`, `List.assoc_opt "a" form.files` |
| `part.name` of a file | the first of the pair in `form.files` |
| `part.filename : string option` of a file | `file.filename : string`, empty when the client gave none |

Some forms are judged differently:

- A field of more than 1 MiB and the header of a part of more than 16 KiB are
  errors, unless `~limits` says otherwise. More than 1000 parts are an error too,
  not an empty form.
- A form that is longer than the limit for bodies is an `Error` that the handler can
  show. For a longer one call `Request.set_body_limit` first.
- A part without a `name`, or with a header that is malformed, is an error.
- A file name has no directories: `C:\Users\me\photo.jpg` is `photo.jpg`.
- A file input that was left empty is not in `files`.

### `Signaling` passes on what browsers send

`Kirin.WebRTC.signaling_handler` answered the handshake of a WebSocket and read
nothing after it, so no two browsers ever found each other through it (#138). It is
gone (#173), with `stun_servers_handler` and `routes`, and with what `WebRTC.Signaling`
had for applications that did the rest themselves: `create_server`, `join_room`,
`leave_room`, `get_peers`, `room_exists`, `get_or_create_room`, `message`,
`encode_message` and `decode_message`.

`Kirin.Signaling.join` does all of it in a route of the application, which so decides
who may come:

#### Migration

```ocaml
(* Before *)
let routes = Kirin.WebRTC.routes ()

(* After *)
let relay = Kirin.Signaling.create ()

let join req =
  Kirin.Signaling.join relay req
    ~room:(Kirin.param "room" req)
    ~ice_servers:[ { urls = [ "stun:stun.example.com:3478" ]; username = None; credential = None } ]

let routes = [ Kirin.get "/webrtc/:room" join ]
```

The page does not have to ask for the STUN servers: they are in the first message,
and there are none without `~ice_servers`. The other messages have changed as well,
see the [API guide](docs/API.md#signaling).

### `kirin_htmx` is for htmx 2, and its elements are those of `Kirin.Html`

The library put HTML together with `Printf.sprintf` and escaped nothing (#185). What a user
had typed went into the page as it was, for example with `Form.hidden_input ~value`,
`Form.field ~error` and `Oob.error_message`. So a form that showed again what was in it could
run a script.

Now an attribute of htmx has the type `Kirin.Html.attribute`, and the elements come from
`Kirin.Html`. A string is a text there, and cannot be HTML:

```ocaml
(* Before *)
Kirin_htmx.Form.(email_input ~name:"email" ~value:typed [ post "/check"; target "#check" ])

(* After *)
open Kirin.Html
module Hx = Kirin_htmx

input [ a_type "email"; a_name "email"; a_value typed; Hx.post "/check"; Hx.target "#check" ]
```

| Before | After |
|---|---|
| `Form.post`, `put`, `patch`, `delete`, `target`, `include_`, `indicator`, `trigger` | the same names in `Hx` |
| `Form.swap "outerHTML"` | ``Hx.swap `Outer_html`` |
| `Form.vals "{\"page\":2}"` | ``Hx.vals [ ("page", `Int 2) ]`` |
| `Form.disable_during` | `Hx.disabled_elt "this"` |
| `Form.trigger_debounce "input" 300`, `trigger_throttle`, `trigger_changed`, `trigger_with_mods`, `trigger_submit` | `Hx.trigger "input delay:300ms"` and so on |
| `Form.required`, `pattern`, `min`, `max`, `step`, `minlength`, `maxlength` | `a_required`, `a_pattern`, ... |
| `Form.form ~action:"/a"` | ``form [ a_method `POST; a_action "/a"; Hx.post "/a" ]`` |
| `Form.input` and the others for a type, `textarea`, `select`, `option`, `submit`, `field` | the elements of `Kirin.Html` |
| `Form.validate_on_blur ~url` | `Hx.post url` and `Hx.trigger "blur"` |
| `Oob.div`, `div_target`, `delete`, `append_to_list` and the others | any element with ``Hx.swap_oob `Outer_html``, or with `~target` |
| `Oob.response ~main_content parts` | `Kirin.fragment (concat (main :: parts))` |
| `Headers.trigger`, `trigger_with_data` | `Hx.Response.trigger event ~detail`, once for each event |
| `Headers.trigger_after_swap`, `trigger_after_settle` | ``Hx.Response.trigger ~after:`Swap`` and ``~after:`Settle`` |
| `Headers.push_url "/a"`, `replace_url` | ``Hx.Response.push_url (`Address "/a")`` |
| `Headers.redirect "/a" response` | `Hx.redirect "/a" req` |
| `Headers.refresh response` | `Hx.Response.refresh` |
| `Headers.location ?target ?swap ?source address response`, `location_simple` | `Hx.Response.location ~target ?swap address` |
| `Headers.reswap`, `reswap_typed`, `reswap_with_modifiers` | `Hx.Response.reswap ?modifiers style` |
| `Headers.retarget`, `reselect` | the same names in `Hx.Response` |
| `is_htmx`, `is_boosted`, `Headers.is_htmx_request` | `Hx.Request.is_htmx`, `is_boosted`, and `wants_fragment` |
| `Headers.current_url`, `trigger_id`, `trigger_name`, `target_id`, `prompt_response` | `Hx.Request.current_url`, `trigger`, `trigger_name`, `target`, `prompt` |
| `Kirin_htmx.response body`, `Kirin.htmx`, `Kirin.Response.htmx` | `Kirin.fragment html`, and `Hx.Response` for the fields |
| `htmx_script`, `hyperscript_script`, `alpine_script`, `all_scripts` | `script [ a_src address; a_integrity hash; a_crossorigin "anonymous" ]` |
| `loading_css` | htmx has these rules itself |
| `dismissable_alert`, `infinite_scroll`, `search_input`, `click_to_edit`, `delete_with_confirm`, `lazy_load` | the element with its attributes. `examples/shopping_list` can edit and delete |
| `Extensions.use [ "ws" ]` and the attributes of extensions | `attribute "hx-ext" "ws"`, ... |
| `Hyperscript`, `Alpine` | `attribute "_" "on click remove me"`, `attribute "x-data" "{ open: false }"` |

- `Form.form` wrote no `method` and no `action`. Until htmx had loaded, the browser sent such a
  form with `GET`, and what was typed, a password too, was in the address bar and in logs.
  A form that has only `Hx.post` does the same.
- The scripts came from a CDN without a hash, and the one of htmx was 1.9.10. In htmx 2, a
  `DELETE` has its fields in the query and not in the body, and `hx-on` is written
  `hx-on:click`.
- A handler that answers one address with a page or with a part of it should use
  `Hx.respond`, which keeps the part out of the caches of a CDN.
- `Hx.config ()` in the `head` makes htmx show an answer with the status 422. Without it,
  htmx shows no answer from 400 on. It also makes htmx look for `hx-swap-oob` only at the top
  of an answer.
- `Hx.only_html` belongs around the router. htmx reads every answer as HTML, also
  `Kirin.text`, `Kirin.json` and a download.

### JSON for a script of a page is written by `Kirin.Json.for_script`

The functions with which the adapters escaped by themselves are gone (#185).

| Before | After |
|---|---|
| `Kirin_react.Data.escape_for_html_embed (Yojson.Safe.to_string json)` | `Kirin.Json.for_script json` |
| `Kirin_react.Data.is_safe_for_embed json` | always so with `Kirin.Json.for_script` |
| `escape_for_html` in `Kirin_vue.Data` and `Kirin_svelte.Data`, `Kirin_solid.Data.escape_for_js`, `Kirin_preact.Hydrate.escape_json` | `Kirin.Json.for_script json` |
| `Codegen.escape_ts_string text` of Angular, Qwik and Vue, between quotes | ``Kirin.Json.for_script (`String text)``, which has its quotes |

What the adapters write is different, too:

- `data-props` of an island of Solid or Svelte, and `props` of one of Astro, is JSON for a
  script that reads the attribute. Before, it had a backslash or `\u0022` where the quotes
  are, and the one of Astro ended at the first quote. Take out what a script did about this.
- `Kirin_alpine` escapes the values of attributes. Write an expression as Alpine reads it,
  such as `Directive.show "count > 0 && open"`. One with `&amp;` would be escaped twice.
- `Kirin_alpine` writes names as strings: `Alpine.data("counter", () => ({ "count": 0 }))`.

`Kirin.json` and the JSON of a problem have the same escapes. Every program that reads JSON gets
the same value, but a test that compares the text of an answer has to compare the value now.

### `Kirin_react.static_routes` shows the build with `Kirin.Static`

The files of `dist_dir` are read when the routes are made (#170). What is different:

- A `dist_dir` that is not there raises `Failure`, and with `index_fallback` a missing
  `index.html` raises `Invalid_argument`. Before, the server started and answered every
  request with a 404. After a new build, start the program again.
- Browsers keep only those files for a year that the manifest lists, because Vite puts a
  hash into their names. They ask for the others each time. Before, everything was
  `immutable`, also `index.html`: who had been there did not see a new release for a year.
- Names that start with a dot, such as `.env` and `.vite/manifest.json`, are not shown, and
  a link that leads out of the directory is not followed.
- A path that ends like the name of a file, and is none, is a 404. Before, it got
  `index.html`, so a browser took a page for a script.

| Before | After |
|---|---|
| `Vite.mime_type_of path` | `Kirin.Media_type.(of_name default) path` |
| `Vite.serve_file path` | `Kirin.file path req` |
| `Vite.static_handler ~config ~manifest` | `Vite.static_routes ~config ()` |

### `Handler.serve_static` of the Angular, Astro and Qwik adapters takes the request

It asks `Kirin.Static.live` (#170), so a browser that has the file already gets a 304. The
header fields of a file have names in small letters, such as `content-type`, and there are
more of them. The names that start with a dot and the links out of the directory are gone,
and so are paths with `..` that a program has decoded by itself. The same holds for the
pages that were made before.

<!-- with module Handler = Kirin_angular.Handler -->
```ocaml
(* Before *)
Handler.serve_static config request.path

(* After *)
Handler.serve_static config request
```

### Pages of `Kirin_angular` are private unless the configuration says otherwise

`Handler.default_config` said `public, max-age=3600` for every page that the engine
makes. The engine gets the cookies of the request, so a page can be for one user, and
the default is `private, no-cache` now (#170).

<!-- with module Handler = Kirin_angular.Handler -->
```ocaml
(* As before, when the pages are the same for everybody *)
let config =
  { Handler.default_config with cache_control = Some "public, max-age=3600" }
```

### TanStack `default_error_handler` takes a request and hides the exception

`Kirin_tanstack.Handler.default_error_handler` changed from
`exn -> 'a -> Kirin.Response.t` to
`exn -> Kirin.Request.t -> Kirin.Response.t` (#96). A call whose second
argument is not a `Kirin.Request.t` no longer compiles.

It also returns a different response: a 500 without the exception text,
as `Kirin.server_error ()` does. Before, it returned an HTML page with the
exception inside `<pre>`. The exception is logged server-side.

`Handler.create_handler` now passes any exception raised while handling
a request to `config.error_handler`, and re-raises
`Eio.Cancel.Cancelled`. Before, the exception left `create_handler`, so
an outer middleware could catch it.

#### Migration

```ocaml
(* Before *)
let resp = Kirin_tanstack.Handler.default_error_handler exn ()

(* After *)
let resp = Kirin_tanstack.Handler.default_error_handler exn req

(* After: let an outer middleware keep handling the exceptions *)
let config =
  { (Kirin_tanstack.Handler.default_config manifest) with
    Kirin_tanstack.Handler.error_handler = (fun exn _req -> raise exn) }
```

### Solid data has paths below `/_data`

`Kirin_solid.data_routes` puts the data of the page `/users/:id` at
`/_data/users/:id` instead of `/users/:id.data` (#169). There the parameter was called
`id.data`, so a loader never found its `id`.

### Solid data loaders take `Kirin.Request.params`

In `Kirin_solid.data_routes` and `Kirin_solid.Handler.data_handler`,
the loader argument `params` changed from `'a list` to
`Kirin.Request.params`, which is `(string * string) list` (#85). A
loader that treats `params` as another list type, such as
`string list`, no longer compiles. Before, `params` was always `[]` at
run time. It now holds the matched route parameters.

#### Migration

```ocaml
(* Before: compiled, but params was always [] *)
let post_loader ~url:_ ~(params : string list) =
  match params with
  | [ id ] -> Kirin_solid.Router.Data (`String id)
  | _ -> Kirin_solid.Router.NotFound

(* After: look parameters up by name *)
let post_loader ~url:_ ~(params : Kirin.Request.params) =
  match List.assoc_opt "id" params with
  | Some id -> Kirin_solid.Router.Data (`String id)
  | None -> Kirin_solid.Router.NotFound
```

### `cors` takes the origins, and needs no lists of methods and headers

`cors` takes `` `Only [ "https://app.example.com" ]`` or `` `Any`` in place of a record
(#172). `Middleware.cors_config` and `Kirin.default_cors_config` are gone.

A page may use the methods and the header fields that it asks for. The lists of both kept
nobody away: a browser looks at them only for pages that the server has let in, and other
programs do not look at them at all.

`` `Any`` together with `~credentials:true` raises `Invalid_argument`. Before, it let
every page read what belongs to the user. So does an origin that no browser sends, such as
`"https://example.com/"` or `"https://*.example.com"`.

#### Migration

```ocaml
(* Before *)
let config = {
  Kirin.default_cors_config with
  origins = [ "https://app.example.com" ];
  credentials = true;
  max_age = Some 600;
}
let app = Kirin.cors ~config () handler
let public = Kirin.cors () handler

(* After *)
let app =
  Kirin.cors ~credentials:true ~max_age:600. (`Only [ "https://app.example.com" ]) handler
let public = Kirin.cors `Any handler
```

Around a whole application, `cors` lets the pages use every method. To let them read
only, put it around the `GET` routes:

```ocaml
Kirin.router (Kirin.through [ Kirin.cors `Any ] public_reads @ writes)
```

### A rate limit is a number and a time, and the proxies have to be named

`rate_limit` takes how many requests a client may send, and in how many seconds
(#171). The record with `requests_per_second` and `burst_size` is gone, and with it
`Ratelimit.default_config`, `check_rate_limit`, `add_rate_limit_headers`,
`limit_exceeded_response`, `Store`, `Storage` and `middleware_with_storage`.

Each `rate_limit` counts for itself, from the moment when it is made. Before, all of
them shared one count for each client.

Who a client is comes from `Request.client`: the address of the connection, or the
address that a proxy has seen, if `behind_proxies` names that proxy (#125, #171). It
used to be the first entry of `X-Forwarded-For`, then `X-Real-IP`, then `"unknown"`. A
client can write both fields. `Ratelimit.get_client_id` is gone.

#### Migration

`burst_size` requests come at once, and they are back after
`burst_size /. requests_per_second` seconds:

```ocaml
(* Before *)
let config = { Kirin.requests_per_second = 10.; burst_size = 20 }
let app = Kirin.rate_limit ~config handler

(* After *)
let app = Kirin.rate_limit 20 ~per:2. handler

(* After, behind a proxy with an address in 10.0.0.0/8 *)
let app = Kirin.behind_proxies [ "10.0.0.0/8" ] @@ Kirin.rate_limit 20 ~per:2. @@ handler
```

Without `behind_proxies`, all clients behind a proxy share one limit.

`~get_key` is now `~key`. A limit that several processes share, which needed a
`Storage`, is a middleware that asks the store and answers with
`Kirin.Ratelimit.too_many ~retry_after`.

### `Graphql_relay.connection_from_list` returns a `result`

`connection_from_list` returns
`('node connection, connection_error) result` (#114). It used to read
any cursor it could not parse as index 0. A bad `after` then returned
the first page, and a bad `before` returned an empty page. It now
returns `Error` for:

- a cursor this module did not issue (`Malformed_cursor`)
- a cursor outside the list (`Cursor_out_of_range`), for example one
  issued for a longer version of the list
- a negative `first` or `last` (`Negative_first`, `Negative_last`)

`first` and `last` above `?max_page_size` (default
`default_max_page_size`, 1000) are clamped, so a page has at most that
many edges.

#### Migration

Resolve the connection field with `io_field`, so that the error reaches
the client in the `errors` array:

<!-- with open Kirin_graphql -->
```ocaml
(* Before *)
field "users" ~typ:(non_null user_connection)
  ~args:(Graphql_relay.args ())
  ~resolve:(fun _ () first after last before ->
    Graphql_relay.(connection_from_list users (get_args first after last before)))

(* After *)
io_field "users" ~typ:(non_null user_connection)
  ~args:(Relay.args ())
  ~resolve:(fun _ () first after last before ->
    Relay.(
      connection_from_list users (get_args first after last before)
      |> Result.map_error to_error))
```

### GraphQL: routes in the router, and checks before anything runs

`Kirin_graphql` runs operations itself (#199). Before, the library `graphql` did, and it
finds a mistake only when the execution gets there. Types, fields and arguments are written as
before. Around them this has changed:

| Before | Now |
|---|---|
| `Graphql.handler schema` for POST, `Graphql.introspection_handler schema` for GET | `routes "/graphql" schema ~context` is both |
| `Graphql.middleware ~path schema`, in front of the router | `routes path schema ~context`, in it |
| `Graphql.batched_handler ~max_batch:10 schema` | `routes` with `~limits:{ default_limits with batch = 10 }`. Without it an array gets 422 |
| `?make_ctx` | `~context`. For a schema without one it is `ignore` |
| `~enable_introspection:false`, which answers 403 | `~introspection:false`, which answers 422 |
| `Graphql.playground_handler`, and the page of `middleware` | [a route of your own](docs/API.md#graphiql) with GraphiQL |
| `Graphql.execute schema ~ctx ~query ()` with ``Ok (`Response json)`` or `Error json` | `execute schema ~ctx query` is the answer in both cases, as `Yojson.Safe.t` |
| `execute ~variables`, a JSON value | a list of names and values |
| `Graphql.Schema.typ`, `.field`, `.schema`, `.abstract_typ`, `.add_type` | `typ`, `field`, `schema`, `abstract_typ`, `add_type` |
| `fun { Schema.ctx; _ } () ->` in a resolver | `fun info () ->`, with `info.ctx` |
| `info.field` and `info.fragments` | `info.wants [ "author"; "name" ]` |
| `Error "text"` from an `io_field` | `Error (error "text")`, with `~code` for programs |
| `~deprecated:(Schema.Deprecated (Some "why"))` | `~deprecated:"why"` |
| `scalar ~coerce` with a `Yojson.Basic.t` | with a `Yojson.Safe.t` |
| `Graphql_relay.connection_error_message` | `Relay.to_error`, an error for the client |
| `Graphql.graphql_request`, `parse_request`, `convert_variables`, `yojson_to_const_value`, `basic_to_safe` | gone. `routes` and `execute` read a request |
| `Graphql.graphql_error`, `error_response`, `error_with_location`, `error_with_path` | gone. `error` is for resolvers, and the path is added |

```ocaml
(* Before *)
let app = Kirin.Graphql.middleware schema @@ Kirin.router [ Kirin.get "/" home ]

(* After *)
let app =
  Kirin.router (Kirin.get "/" home :: Kirin_graphql.routes "/graphql" schema ~context:ignore)
```

```ocaml
(* Before *)
let routes =
  [ Kirin.post "/graphql" (Kirin.Graphql.batched_handler ~max_batch:5 schema);
    Kirin.get "/graphql" Kirin.Graphql.playground_handler ]

(* After *)
let routes =
  let limits = { Kirin_graphql.default_limits with batch = 5 } in
  Kirin.get "/graphiql" (fun _ -> Kirin.html page)
  :: Kirin_graphql.routes "/graphql" schema ~limits ~context:ignore
```

```ocaml
(* Before *)
let answer =
  match Graphql.execute schema ~ctx ~query ~variables:(`Assoc [ ("id", `Int 1) ]) () with
  | Ok (`Response json) | Error json -> Graphql.basic_to_safe json
  | Ok (`Stream _) -> `Null

(* After *)
let answer = Kirin_graphql.execute schema ~ctx query ~variables:[ ("id", `Int 1) ]
```

<!-- with
open Kirin_graphql
module Posts : sig val with_id : 'pool -> string -> 'post option end
-->
```ocaml
(* Before *)
io_field "post" ~typ:post
  ~args:Arg.[ arg "id" ~typ:(non_null id) ]
  ~resolve:(fun { Schema.ctx = pool; _ } () id ->
    match Posts.with_id pool id with
    | Some _ as post -> Ok post
    | None -> Error "There is no such post")

(* After *)
io_field "post" ~typ:post
  ~args:Arg.[ arg "id" ~typ:(non_null id) ]
  ~resolve:(fun info () id ->
    match Posts.with_id info.ctx id with
    | Some _ as post -> Ok post
    | None -> Error (error ~code:"NOT_FOUND" "There is no such post"))
```

The resolver of a `subscription_field` gets a function that sends one value, in place of
returning a `Seq.t`. No client has ever got these values: a subscription was a 400.

<!-- with open Kirin_graphql -->
```ocaml
(* Before *)
subscription_field "tick" ~typ:(non_null int) ~args:Arg.[] ~resolve:(fun _ -> Ok ticks)

(* After *)
subscription_field "tick" ~typ:(non_null int) ~args:Arg.[]
  ~resolve:(fun _ send ->
    Seq.iter send ticks;
    Ok ())
```

For clients this is different:

- Mistakes in an operation are found before anything runs, also those that the library did not
  look for: [What is checked](docs/API.md#what-is-checked).
- An operation that does not fit has the status 422, and 400 is for a text that cannot be read.
  Whatever is not a 2xx has the type `application/graphql-response+json`, and who asks for this
  type gets 294 for data with errors: [all statuses](docs/API.md#http).
- An operation has at most 5,000 fields and fragments, counted with its fragments written out,
  200 of them inside each other, and 1,000,000 bytes (#174). `~limits` changes that:
  [How large an operation may be](docs/API.md#how-large-an-operation-may-be).
- Errors have a code in `extensions`. An exception of a resolver is an error of its field, and
  no longer a 500 for the whole request.
- After a field that failed and cannot be null, nothing more of a mutation runs.
- A list with a failed item that can be null has `null` in its place, and is not `null` itself.
- An `Int` of more than 32 bits is an error, as GraphQL says.
- The types of the roots are called `Query`, `Mutation` and `Subscription`, with a capital. A file
  with the schema that was made before, for the compiler of Relay for example, has the old names.
- Two operations or two fragments with one name are refused, and so are `variables` that are
  neither an object nor `null`, and an `operationName` that is no text (#174).
- Only a POST runs a mutation; any other method gets 405 for one (#174).

A schema is checked when it is made: one with an object that does not have the fields of its
interface, or with two different types of one name, raises `Invalid_argument`.

### tRPC mutations need a POST

A GET for a mutation gets 405, and one for a procedure that does not exist gets 404
instead of 500 (#174). The client library of tRPC sends mutations with a POST.

`Kirin_trpc.Handler.route` is gone: it made a route for GET only. `Kirin_trpc.routes` makes
those for both methods.

### A POST of JSON has to say that it is JSON

`Kirin.validated`, `Kirin.Input.json`, `Kirin_graphql` and `Kirin_trpc` look at the
`Content-Type`, and answer 415 when it is something else or missing (#174). GraphQL and tRPC
take `application/json`, the others also types that end in `+json`. A form on another site can
send a text that is JSON, with the cookies of a user, but it cannot send this type.

`curl -d` and `fetch` with a text send another type unless they are told:

```sh
# Before
curl -d '{"name":"Mina"}' localhost:8000/users

# After
curl -H 'Content-Type: application/json' -d '{"name":"Mina"}' localhost:8000/users
```

```js
// Before
fetch('/users', { method: 'POST', body: JSON.stringify(user) })

// After
fetch('/users', {
  method: 'POST',
  headers: { 'Content-Type': 'application/json' },
  body: JSON.stringify(user),
})
```

Tests that make their requests with `Kirin.Request.make` need the header too.
`Kirin_client.json` sends it. `Kirin.json_body` takes a body of any type, as before.

### `kirin-testing` takes the place of `Kirin.Testing`

`Kirin.Testing` had requests and responses of its own, and no handler of Kirin could take
them (#186). So a test could look at the answers of a `Mock`, but not at those of the
application. Now it asks the application itself: with `Kirin.Server.answer` for one
request, and with the package `kirin-testing` for everything that needs a client,
time or another server.

#### Migration

<!-- with module My_app : sig val routes : client:Kirin_client.t -> Kirin.handler end -->
```ocaml
(* Before *)
open Kirin.Testing

let a_profile () =
  let users =
    Mock.create ()
    |> Mock.on_json ~meth:(Some `GET) ~path:"/users/7" ~status:`OK
         (`Assoc [ "name", `String "Ann" ])
  in
  let answer = Mock.handle users (Test_request.get "/users/7") in
  Assert.status_code 200 answer;
  Assert.json_path_string "name" "Ann" answer

(* After *)
module Client = Kirin_client
module T = Kirin_testing

let a_profile () =
  T.run @@ fun t ->
  let user _req = Kirin.json (`Assoc [ "name", `String "Ann" ]) in
  T.serve t "https://users.example" (Kirin.router [ Kirin.get "/users/7" user ]);
  T.serve t "http://localhost" (My_app.routes ~client:(T.client t));
  let page = T.ok (Client.get (T.client t) "http://localhost/profile/7") in
  assert (page.status = `OK);
  assert (page.body = "Ann")
```

| Before | Now |
|---|---|
| `Test_request.get`, `with_header` and the others | `Kirin.Request.make`, and `Kirin.Server.answer` for the response |
| `Test_request.post_json` | `Kirin_client.post` with `~body:(Kirin_client.json value)` |
| `Test_request.with_cookie` | `Kirin_testing.visitor`, which keeps the cookies that a server sets |
| `Test_response`, `Assert` | `Kirin.Response`, or the fields of the response of a client, with the checks of a test framework |
| `Json_path` | `Kirin.Schema.decode`, or `Yojson.Safe.Util` |
| `Mock` | a handler with `Kirin_testing.serve` |
| `run_test`, `run_tests` | a test framework, such as Alcotest |
| `with_temp_file`, `with_temp_dir` | `Filename.temp_file`, `Filename.temp_dir`. The test removes them |
| `random_int` | `Random.int_in_range` |
| `random_string`, `random_email` | nothing |

## v1.x to v2.0.0

All breaking changes in Kirin v2.0.0, with migration steps.

### 1. WebRTC Module Restructure

The internal mock PeerConnection and DataChannel modules were removed. The WebRTC adapter
now wraps the real `ocaml-webrtc` library.

#### Removed Modules

- `Kirin.WebRTC.PeerConnection` -- removed entirely
- `Kirin.WebRTC.DataChannel` -- removed entirely

#### Replacements

| Before (v1.x) | After (v2.0.0) |
|----------------|----------------|
| `WebRTC.PeerConnection.create` | `WebRTC.create_peer ~role:Client ()` |
| `WebRTC.DataChannel.create peer "label"` | `WebRTC.create_datachannel peer ~label:"label"` |
| `WebRTC.PeerConnection.t` | `WebRTC.Peer.t` |

#### Migration

```ocaml
(* Before *)
let pc = Kirin.WebRTC.PeerConnection.create () in
let dc = Kirin.WebRTC.DataChannel.create pc "chat" in
...

(* After *)
let peer = Kirin.WebRTC.create_peer ~role:Client () in
let dc = Kirin.WebRTC.create_datachannel peer ~label:"chat" in
...
```

### 2. WebRTC Type Rename

The ICE state type was renamed to reflect the broader connection state it represents.

| Before (v1.x) | After (v2.0.0) |
|----------------|----------------|
| `Kirin.webrtc_ice_state` | `Kirin.webrtc_connection_state` |

The type now has 6 variants: `New`, `Connecting`, `Connected`, `Disconnected`, `Failed`, `Closed`.

#### Migration

```ocaml
(* Before *)
let state : Kirin.webrtc_ice_state = get_state peer in
...

(* After *)
let state : Kirin.webrtc_connection_state = get_state peer in
...
```

### 3. WebRTC Dead Types Removed

The following types were removed from `webrtc_config` because they are no longer
needed after the switch from mock to real WebRTC:

- `datachannel_state`
- `datachannel_options`
- `default_datachannel_options`

#### Migration

Use the types from `Webrtc.Webrtc_eio` (exposed as `WebRTC.Peer`) directly.

### 4. Stream EOS Type Change

The end-of-stream signaling mechanism changed from empty string sentinel to `Option`.

| Before (v1.x) | After (v2.0.0) |
|----------------|----------------|
| `string Eio.Stream.t` | `string option Eio.Stream.t` |
| EOS = `""` (empty string) | EOS = `None` |
| Data = `"payload"` | Data = `Some "payload"` |

This prevents false end-of-stream on protocols where empty string is valid data
(e.g., SSE heartbeat, WebSocket keep-alive).

#### Migration

```ocaml
(* Before: consuming a stream *)
let rec consume stream =
  let chunk = Eio.Stream.take stream in
  if chunk = "" then () (* EOS *)
  else begin process chunk; consume stream end

(* After: consuming a stream *)
let rec consume stream =
  match Eio.Stream.take stream with
  | None -> ()  (* EOS *)
  | Some chunk -> process chunk; consume stream
```

```ocaml
(* Before: producing to a stream *)
Eio.Stream.add stream "data";
Eio.Stream.add stream ""  (* signal EOS *)

(* After: producing to a stream *)
Eio.Stream.add stream (Some "data");
Eio.Stream.add stream None  (* signal EOS *)
```

The `Response.body` type reflects this change:

```ocaml
(* Before *)
type body = String of string | Stream of string Eio.Stream.t | ...

(* After *)
type body = String of string | Stream of string option Eio.Stream.t | ...
```

### 5. Module Splits via Include Pattern

Several large modules were split into sub-modules for maintainability. The public API
is preserved via `include` re-exports, so most code requires no changes.

| Original Module | Split Into |
|-----------------|------------|
| `validation.ml` | `validation_schema.ml` + `validation_format.ml` |
| `testing.ml` | `testing_mock.ml` + `testing_assert.ml` + `testing_request.ml` + `testing_response.ml` + `testing_json_path.ml` |
| `webrtc_adapter.ml` | `webrtc_config.ml` + `webrtc_signaling.ml` |
| `metrics.ml` | `metric_common.ml` + `metric_counter.ml` + `metric_gauge.ml` + `metric_histogram.ml` + `metric_summary.ml` + `metric_prometheus.ml` |
| `openapi.ml` | `openapi_schema.ml` + `openapi_ui.ml` |

#### Migration

If you import `Kirin.Validation`, `Kirin.Testing`, `Kirin.Metrics`, etc., no changes
are needed -- the parent module re-exports everything. If you directly reference
sub-module files in your build system, update the references.

### 6. Maturity Annotations

All modules now carry `@status` annotations in their `.mli` files:

- **stable**: API is locked. Breaking changes only in major versions.
- **needs-work**: Functional but API may be refined in minor versions.
- **experimental**: API may change at any time. Not covered by semver guarantees.

Experimental modules: all SSR adapters (React, Vue, Svelte, Angular, Astro, Qwik,
Preact, Solid, Lit, Alpine, Remix, HTMX, TanStack, Browser), MCP adapter, WebRTC
adapter, tRPC.

### Summary of Required Actions

1. **WebRTC users**: Replace `PeerConnection`/`DataChannel` with `create_peer`/`create_datachannel`/`Peer`.
2. **WebRTC users**: Rename `webrtc_ice_state` to `webrtc_connection_state`.
3. **Streaming users**: Update stream consumers/producers for `string option` instead of `string`.
4. **All users**: Review experimental module usage -- those APIs are not covered by semver stability guarantees.
