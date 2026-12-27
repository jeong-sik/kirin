# Kirin API Reference

Complete API documentation for the Kirin OCaml web framework.

## Table of Contents

- [Packages](#packages)
- [Core Types](#core-types)
- [Server](#server)
- [Logs, Metrics and Traces](#logs-metrics-and-traces)
- [Request](#request)
- [Typed Input](#typed-input)
- [Response](#response)
- [Router](#router)
- [OpenAPI](#openapi)
- [Middleware](#middleware)
- [Static Files](#static-files)
- [Cookies](#cookies)
- [Signed Values](#signed-values)
- [Requests from Other Sites](#requests-from-other-sites)
- [Sessions](#sessions)
- [Access](#access)
- [Passwords](#passwords)
- [JSON Web Tokens](#json-web-tokens)
- [Login with Another Site](#login-with-another-site)
- [HTML](#html)
- [Templates](#templates)
- [Internationalization](#internationalization)
- [WebSocket](#websocket)
- [Hub](#hub)
- [Server-Sent Events](#server-sent-events)
- [HTTP Client](#http-client)
- [Model Context Protocol](#model-context-protocol)
- [WebRTC](#webrtc)
- [gRPC](#grpc)
- [GraphQL](#graphql)
- [Multipart Forms](#multipart-forms)
- [Caching](#caching)
- [Compression](#compression)
- [Rate Limiting](#rate-limiting)
- [Database](#database)
- [Background Work](#background-work)
- [Testing](#testing)
- [React Integration](#react-integration)

---

## Packages

A server needs the package `kirin` and nothing else of this table. Each of the others brings
libraries that not every server uses. The name of the package is also the name that goes
into `libraries` in the `dune` file, and the module has the same name with an underscore.

| Package | Module | For |
|---|---|---|
| `kirin` | `Kirin` | the server, and everything below that names no other package |
| `kirin-tls` | `Kirin_tls` | [HTTPS](#https) |
| `kirin-client` | `Kirin_client` | [requests to other servers](#http-client) |
| `kirin-testing` | `Kirin_testing` | [the tests of an application](#testing), without sockets |
| `kirin-oauth` | `Kirin_oauth` | [logins at other sites](#login-with-another-site), [JSON Web Tokens](#json-web-tokens) |
| `kirin-db` | `Kirin_db` | [PostgreSQL and SQLite](#database), migrations, [sessions in a table](#stores) |
| `kirin-postgresql` | `Kirin_postgresql` | the driver for PostgreSQL, and the codes of its errors |
| `kirin-graphql` | `Kirin_graphql` | [GraphQL](#graphql) |
| `kirin-grpc` | `Kirin_grpc` | [gRPC](#grpc), on a port of its own |
| `kirin-webrtc` | `Kirin_webrtc` | [an end of a WebRTC connection](#an-end-in-ocaml), for experiments |
| `kirin-browser` | `Kirin_browser` | what a page written in OCaml needs of the browser |

The package `kirin` has more than one library. A program links those that it names:

| Library | Module | For |
|---|---|---|
| `kirin.auth` | `Kirin_auth` | [sessions](#sessions), [checks](#access), [passwords](#passwords) |
| `kirin.mcp` | `Kirin_mcp` | the [Model Context Protocol](#model-context-protocol) |
| `kirin.http` | `Kirin_http` | the server below the handlers, which `Kirin.run` starts |

---

## Core Types

<!-- interface of Kirin -->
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

Start Eio, and serve until a signal stops the server.

```ocaml
val start :
  ?config:config -> ?host:string -> ?port:int -> ?tls:Kirin_http.Secure.t ->
  ?on_ready:(Eio.Net.Sockaddr.stream -> unit) -> handler -> unit
```

```ocaml
let () = Kirin.start ~port:3000 @@ Kirin.router routes
```

`host`, `port` and `tls` replace those of `config`. `on_ready` gets the address when
clients can connect. By default a line in the log has the URL. `tls` is for
[HTTPS](#https).

### `Kirin.run`

The same, inside a program that has more to do than to serve:

```ocaml
let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  match Kirin_db.connect ~sw ~env "sqlite3:app.db" with
  | Error e -> failwith (Kirin_db.error_to_string e)
  | Ok db ->
    Kirin.run ~sw ~env (routes db);
    print_endline "The server has stopped"
```

A program can have several servers, each with a `run` of its own. SIGTERM stops all
of them. `Kirin.Server.stop_on_signal` tells it to the rest of the program, such as
a loop that takes jobs.

`run` also takes `~stop`, a promise that stops the server when it is resolved. It
leaves the signals alone then.

`Kirin.Server.serve ~env ~socket handler` serves on a socket that you are
listening on already. It leaves signals and [the times of a stop](#stopping) to the
caller, who has `~leaving` and `~stop` for that.

### Configuration

<!-- interface of Server -->
```ocaml
type config = {
  host : string;          (* "127.0.0.1" *)
  port : int;             (* 8000 *)
  tls : Kirin_http.Secure.t option;             (* None *)
  http2 : http2;          (* `With_tls, or `Never, or `Always *)
  backlog : int;          (* 128 *)
  reuse_port : bool;      (* false *)
  domains : int;          (* 1 *)
  max_connections : int;  (* 1000 *)
  max_requests : int;     (* 10000 *)
  max_unsent : int;       (* 268435456 *)
  limits : Limits.t;
  notice : float;         (* 0 *)
  grace : float;          (* 8 *)
  cleanup : float;        (* 5 *)
  on_finished : Finished.t -> unit;  (* Logger.finished *)
  metrics : Metrics.t option;        (* None *)
  tracer : Trace.t option;           (* None *)
}

val default_config : config
```

- `host`: 127.0.0.1 is reached from the same machine only. `"0.0.0.0"` is every
  IPv4 address of the machine, and `"::"` every address. A server in a container
  needs one of these.
- `port`: 0 takes a free one, which `on_ready` gets.
- `tls` and `http2`: see [HTTPS](#https) and [HTTP/2](#http2).
- `reuse_port`: several processes may listen on the port, see
  [Several Processes](#several-processes). Without it a port that is taken is an
  error, `Kirin.Server.Cannot_listen`.
- `domains`: how many cores run handlers. With more than one, two handlers can run
  at the very same time, and what they share needs a lock, every `ref` and
  `Hashtbl` included. `Kirin_db`, `Kirin.Pool` and `Kirin.Hub` may be shared. See
  [Several Domains](#several-domains).
- `max_connections`: at the limit new clients wait. For many WebSockets or event streams,
  `max_requests` has to go up with it.
- `max_requests` and `max_unsent`: see [Too Much to Do](#too-much-to-do).
- `notice`, `grace` and `cleanup`: see [Stopping](#stopping).
- `on_finished`, `metrics` and `tracer`: see [Logs, Metrics and
  Traces](#logs-metrics-and-traces).

### Settings

A program reads its settings from the environment with a [schema](#schemas), when it
starts:

```ocaml
type settings = { port : int; database : string; debug : bool }

let settings =
  Kirin.Settings.from_environment
    Kirin.Schema.(
      let+ port = field "PORT" ~default:8000 (int ~minimum:1 ~maximum:65535 ())
      and+ database = field "DATABASE_URL" (string ~min_length:1 ())
      and+ debug = field "DEBUG" ~default:false bool in
      { port; database; debug })
```

A mistake ends the program at once, with a list of everything that is missing or wrong.
What the settings are does not stand there, since one of them may be a password:

```
Fatal error: exception Settings in the environment are missing or wrong:
  PORT must be a whole number
  DATABASE_URL is required
```

The message of a function of your own, in `Schema.map`, does stand there. Let it say how the
setting has to look, and not what it is.

### HTTPS

The package `kirin-tls` has TLS 1.2 and 1.3. A program without it does not carry the code.

```ocaml
(* (libraries kirin kirin-tls) *)
let () =
  match
    Kirin_tls.Certificate.load ~chain:"/etc/ssl/example.com/fullchain.pem"
      ~key:"/etc/ssl/example.com/privkey.pem"
  with
  | Ok certificate ->
    Kirin.start ~host:"0.0.0.0" ~port:443 ~tls:(Kirin_tls.server certificate) routes
  | Error error -> Format.eprintf "%a@." Kirin_tls.Certificate.pp_error error; exit 1
```

`chain` begins with the certificate of the server. Those of who has signed it follow.
Once a minute the server looks at both files, so a certificate that was renewed needs no
restart: connections that begin later get the new one. When the new files cannot be used,
or when nobody has renewed the certificate in time, there is an error in the log that
begins with `TLS:`.

A server has one port. Who comes without HTTPS, because a link says `http://`, is sent to
the right place by a second one:

```ocaml
let serve certificate =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let host = "0.0.0.0" and tls = Kirin_tls.server certificate in
  Eio.Fiber.both
    (fun () -> Kirin.run ~sw ~env ~host ~port:443 ~tls routes)
    (fun () -> Kirin.run ~sw ~env ~host ~port:80 (Kirin.moved_to "https://example.com"))
```

One signal stops both. With [`~https_for`](#security-headers) browsers do not even try
without HTTPS the next time.

On the machine of a developer the program can make a certificate for itself:

```ocaml
let () =
  match
    Kirin_tls.Certificate.generate ~directory:".certificate" [ "localhost"; "127.0.0.1" ]
  with
  | Ok certificate -> Kirin.start ~port:8443 ~tls:(Kirin_tls.server certificate) routes
  | Error error -> Format.eprintf "%a@." Kirin_tls.Certificate.pp_error error; exit 1
```

Nobody trusts it, except for who is told to: `curl --cacert
.certificate/kirin-authority.pem https://localhost:8443/`. The directory also has the key,
so it does not belong into a repository.

- A client that does not speak TLS gets a 400 that says so. The log has a line about each
  connection without an agreement, and `kirin_tls_failures_total` counts them.
- The handshake has to be over within `limits.head`.
- `Request.scheme` is `` Some `Https ``.
- Keys are made from random numbers of the operating system. A program that chooses
  another generator of `mirage-crypto-rng` itself must not take Fortuna when several domains
  use it: it has no lock, so two connections could get the same numbers. That can also be a
  server and [the domain with the state](#several-domains), which asks another server
  something.
- There are no certificates of clients, and there is one certificate for all names: a
  server that needs more of TLS stands behind a proxy that has it.

### HTTP/2

With HTTP/2 a client asks for many things at the same time over one connection. With
HTTP/1.1 a browser opens six, and on each of them the next request waits for the response
to the one before. Handlers do not notice the difference. The log and the traces have the
protocol of each request.

| `http2` | |
|---|---|
| `` `With_tls `` | A client that can do both gets HTTP/2. That is what browsers do, and they speak it with TLS only. |
| `` `Always `` | Also without TLS, for a proxy that was told to: it begins with HTTP/2 at once, and does not ask before. Who begins with HTTP/1.1 gets that. |
| `` `Never `` | HTTP/1.1 only |

A browser opens a WebSocket on a connection of its own, with HTTP/1.1. Trailers after a
response, such as [gRPC](#grpc) needs them, are not there: `Kirin_grpc` has its own server.

A client that opens streams and gives them up at once makes work for nothing. So do some
other orders. Each connection may give 100 of them in a second, and 1,000 at once. A
connection that gives more is closed.

### Stopping

SIGTERM and SIGINT (Ctrl-C) stop a server in steps:

1. For `notice` seconds it serves as before, but `/ready` of `Kirin.Health` answers
   503, and each connection ends with its next response. A load balancer has the
   time to look for another server.
2. It takes no new clients. WebSockets and the streams of `Kirin.Sse.follow` end, so
   that their clients connect again, elsewhere. Running requests and
   `Kirin.Request.background` have `grace` seconds. What is left is cancelled.
3. `Kirin.run` returns, and the program does what comes after it. A program that is
   still there after `cleanup` seconds is ended by SIGALRM.

A second Ctrl-C ends the program at once. A program that is to go on after its
servers, such as a test, calls `Kirin.Server.go_on ()`.

A statement that a database has not answered yet cannot be cancelled. `run` waits one
second for such things, and then returns without them. The switch still waits for
their end. The last spans of a [tracer](#traces) have two seconds more, and the last lines
of the log have one when nobody reads it.

Who sends the signal also decides how long all of this may take, and kills the
program when the time is over:

| | Time | Settings that fit |
|---|---|---|
| [`docker stop`](https://docs.docker.com/reference/cli/docker/container/stop/), [Cloud Run](https://docs.cloud.google.com/run/docs/container-contract) | 10 s | The defaults |
| [Kubernetes](https://kubernetes.io/docs/concepts/workloads/pods/pod-termination/) | 30 s, `terminationGracePeriodSeconds` | `notice = 5.; grace = 20.`, because a pod still gets requests for a moment after the signal |
| [Fly.io](https://docs.fly.io/reference/configuration) | 5 s, `kill_timeout` | `grace = 3.` |
| [Railway](https://docs.railway.com/reference/deployments) | 0 s, `RAILWAY_DEPLOYMENT_DRAINING_SECONDS` | Set the variable to 10 |

With a [tracer](#traces), each `grace` has to be two seconds shorter: `grace = 6.` in place
of the default, and `grace = 1.` for Fly.io.

A handler that waits for something, such as a long poll, should answer when the
server stops. An event stream of `Kirin.Sse.stream` that has no end of its own can do
the same:

```ocaml
let next_message req =
  Eio.Fiber.first
    (fun () -> Kirin.text (await_message ()))
    (fun () ->
      Eio.Promise.await (Kirin.Request.stopping req);
      Kirin.empty `No_content)
```

Work that the client does not wait for goes on after the response, and the server
waits for it when it stops:

```ocaml
let sign_up req =
  let user = create_user req in
  Kirin.Request.background req (fun () -> send_welcome_mail user);
  Kirin.redirect "/welcome"
```

### Health

```ocaml
let health = Kirin.Health.create [ ("database", Kirin_db.health_check db) ]
let app = Kirin.router (Kirin.Health.routes health @ routes)
```

| Route | Answer |
|---|---|
| `/live`, `/livez` | 200, whatever the checks say |
| `/ready`, `/readyz` | 503 when a check is `Unhealthy`, when the server stops, or after `Health.set_ready health false` |
| `/health`, `/healthz` | What each check says; 503 when one is `Unhealthy` |

The checks run at the same time, each of them once for all who ask while it runs. One
that has no answer within half a second is `Unhealthy`; `create ~within` changes that.

A load balancer asks every few seconds, and it asks for the address of the machine. It
takes a 421 of [`hosts`](#host-names) or a 429 of [`rate_limit`](#rate-limiting) for a
server that is not well. So put these two around the other routes only:

```ocaml
let app =
  Kirin.router
    (Kirin.Health.routes health
     @ Kirin.through
         [ Kirin.hosts [ "example.com" ]; Kirin.rate_limit 300 ~per:60. ]
         routes)
```

The first one of the list is the outer one, so a request for another host does not use up
the limit either. A path without a route gets its 404 from the router, and does not count.

A server that has [too much to do](#too-much-to-do) refuses these questions like any other
request. For a load balancer that is the right answer. But Kubernetes ends a program that is
not live, and all of its requests with it. So give its probes a server of their own. It has
limits of its own, nobody outside needs to reach its port, and what is around the routes of
the program, such as a login, is not around these:

```ocaml
let serve ~metrics ~health app =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let config = { Kirin.default_config with host = "0.0.0.0" } in
  let probes =
    Kirin.get "/metrics" (Kirin.Metrics.handler metrics) :: Kirin.Health.routes health
  in
  Eio.Fiber.both
    (fun () -> Kirin.run ~sw ~env ~config:{ config with metrics = Some metrics } app)
    (fun () ->
      Kirin.run ~sw ~env ~port:9090 ~config:{ config with on_finished = ignore }
        (Kirin.router probes))
```

One signal stops both. The probes are not in the log, because of `on_finished = ignore`, and
not in the numbers, because only the other server has `metrics`.

`create ~build` says which version of the program it is, for whoever waits for the new one.
A [metric](#metrics) can say the same:

```ocaml
let build = [ ("version", "1.4.2"); ("commit", "b1946ac") ]
let health = Kirin.Health.create ~build [ ("database", Kirin_db.health_check db) ]
let () = Kirin.Metrics.info metrics "app_build_info" ~help:"What runs here." build
```

### Several Processes

```ocaml
let serve () = Kirin.start ~config:{ Kirin.default_config with reuse_port = true } routes
let () = Kirin.Cluster.start ~workers:4 serve
```

Each worker is a process with a memory of its own: a crash in one does not touch
the others, and a worker that ends is started again. Linux shares the clients out
evenly. macOS gives all of them to one worker.

SIGTERM stops all workers. One that is still there after 15 seconds is killed, and
`start ~grace` changes that. A worker needs its `notice`, `grace` and `cleanup` together, a
second more for what cannot be cancelled, and two more with a [tracer](#traces). With the
settings for Kubernetes above, `~grace:29.` gives them nearly all of its 30 seconds.

Each worker counts for itself, and on the port that they share, any of them answers. So
[metrics](#metrics) need a port of their own in each worker, such as the first one that is
free:

```ocaml
let rec serve_metrics ~sw ~env port =
  match Kirin.run ~sw ~env ~port (Kirin.Metrics.handler metrics) with
  | () -> ()
  | exception Kirin.Server.Cannot_listen { error = System EADDRINUSE; _ } ->
    serve_metrics ~sw ~env (port + 1)

let serve () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let config = { Kirin.default_config with reuse_port = true; metrics = Some metrics } in
  Eio.Fiber.both
    (fun () -> Kirin.run ~sw ~env ~config routes)
    (fun () -> serve_metrics ~sw ~env 9101)
```

With four workers, Prometheus asks 9101 to 9104, and a query with `sum` adds them up. One
process with several `domains` has one set of numbers and needs none of this.

### Several Domains

A domain of OCaml has one core. Its handlers take turns, so a `ref` or a `Hashtbl` that they
share needs no lock, but while one of them computes, all others wait. Within one process there
are two ways to use more cores.

With `domains` above 1, several of them take connections and run handlers. That is for a
program whose state is in its database, or has locks:

```ocaml
let () = Kirin.start ~config:{ Kirin.default_config with domains = 4 } routes
```

`Kirin.Owner` is for a program with state that belongs to one domain, such as a game, or
something with a queue and timers of its own. The state stays where it is, the server runs in
another domain, and handlers send there what needs the state:

```ocaml
let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let owner = Kirin.Owner.here ~sw in
  let rooms = Hashtbl.create 16 in
  let room req =
    let name = Kirin.param "name" req in
    match Kirin.Owner.run owner (fun () -> Hashtbl.find_opt rooms name) with
    | Some people -> Kirin.json (`Int people)
    | None -> Kirin.not_found ()
  in
  Eio.Fiber.fork_daemon ~sw (fun () -> count_people rooms);
  Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) (fun () ->
    Eio.Switch.run (fun sw ->
      Kirin.run ~sw ~env (Kirin.router [ Kirin.get "/rooms/:name" room; health ])))
```

While `count_people` computes, a question about a room waits, and the health check does not,
as long as there is a free connection. Requests that wait keep theirs. When these can be many,
give the probes [a server of their own](#health).

- `run owner fn` returns what `fn` returns, and raises what it raises. `fn` has a fiber of its
  own at the owner, so it may wait there, and others go on meanwhile. Nobody comes in between
  as long as it does not wait, so a few lines without Eio need no lock.
- What comes back is used in two domains. It has to be a value that nobody changes any more,
  and not the table itself, or something that looks into it later, such as a `Seq.t`.
- When the client leaves, or the time of the request is over, `fn` is cancelled. If it has not
  begun, it never does.
- Every call wakes the other domain. One that gets all that a request needs costs less than
  ten. On a virtual machine with four cores, a request that asked the owner once took 35 µs
  longer than one that did not, and one that asked ten times, one after the other, 255 µs.
- `here` ends with its switch, but not before the functions that run. So let the server end
  first, as above: a stream can go on for as long as its client likes.

A handler whose client has left cannot call the owner any more. What has to happen in any case
needs `Eio.Cancel.protect`:

```ocaml
let watch owner room =
  Kirin.stream (fun send ->
    Kirin.Owner.run owner (fun () -> join room);
    Fun.protect
      (fun () -> pass_on room send)
      ~finally:(fun () ->
        Eio.Cancel.protect (fun () -> Kirin.Owner.run owner (fun () -> leave room))))
```

`Kirin.Owner.handler` sends whole handlers there, for routes that use the state everywhere:

```ocaml
let app owner =
  Kirin.router
    (Kirin.get "/assets/*" assets
     :: Kirin.through [ Kirin.Owner.handler owner ] routes_with_state)
```

- The body is read before, so all of it is in memory. A login, CORS and `on_problem` belong
  outside of the owner: there they come before the body, and see a 413 too.
- A stream runs at the owner too, and its pieces go to the client through the domain of the
  connection. Leave files outside: over HTTP/2 only a few responses at a time get their next
  piece, and one that waits for the owner would keep the others waiting.
- `Request.background` and `Request.fork` begin their function at the owner, at once. Nobody
  comes in between there either, nor around a middleware that looks at the response.
- An `on_exception` of the router outside is called where that router is, also for an
  exception of a handler at the owner. It gets the request of there. A middleware at the owner
  that looks at the response waits for it, so others may come in between when a handler raises.
- A WebSocket stays with its connection. Its handler calls `Kirin.Owner.run` for each message
  that needs the state; around it, `Kirin.Owner.handler` is a 500.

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
| `handler` | 30 | Until the handler returns its response, without the time it waits for the body; then the answer is 504. A file that is read while it is sent has the rest of this time until its first 64 KiB are there, or until its head has left: with HTTP/2 that is earlier when the response has to wait for its [turn](#too-much-to-do). |
| `write` | 60 | Until the client has taken the next 64 KiB of a response; less when [many bytes wait](#too-much-to-do) |
| `unread` | 262144 | What a handler left of a body is read and dropped up to this size |
| `close` | 2 | Reading what a client still sends when the server is done with it |
| `streams` | 100 | HTTP/2: requests at the same time on one connection |
| `window` | 262144 | HTTP/2: what a client may send of a body before the handler has read it |

```ocaml
let limits = { Kirin.Limits.default with body_size = 1_000_000 }
let () = Kirin.start ~config:{ Kirin.default_config with limits } routes

(* For some routes *)
let save_video req =
  Kirin.Request.set_body_limit 2_000_000_000 req;
  save (Kirin.Request.body_source req)

let video = Kirin.through [ Kirin.time_limit 600. ] [ Kirin.post "/video" save_video ]
```

`Kirin.Request.set_time_limit seconds req` gives the handler that is running
`seconds` from now.

### Too Much to Do

`limits` are for one client. Two numbers of the configuration are for all of them together,
in all `domains`:

| Field | Default | |
|---|---|---|
| `max_requests` | 10000 | Requests that are not over |
| `max_unsent` | 268435456 | Bytes of responses that wait for their clients |

When one of them is reached, a request gets a 503 with `Retry-After`, and its handler does not
run. The line about the request in the log says which one it was, and the
[metrics](#metrics) count them. The question whether the server is [healthy](#health) is a
request like any other.

With HTTP/1.1 there are never more requests than connections. With HTTP/2 there can be a
hundred on each. WebSockets and event streams count too, so a server with many of them needs a
higher `max_requests`, and a higher `max_connections`.

A client that asks for much and reads nothing keeps a lot in the memory, and a few of them
would fill it. So such clients have to go before anybody gets a 503. Up to a quarter of
`max_unsent` a client has `limits.write` seconds for the next 64 KiB. From there on the time
goes down, and from a half on it is `limits.close`: 2 seconds instead of 60. A small response
that nobody takes needs its place among the requests, so a quarter and a half of
`max_requests` do the same. The time goes down step by step, so who has waited the longest
goes first. Should there ever be `max_requests` responses that wait, a client with HTTP/2 does
not even get a 503 for the next request, but only hears that nothing was done for it and that
it may send it again (`REFUSED_STREAM`).

- A text counts once, however many clients it is on its way to: a page from a cache, or a
  WebSocket message to everybody in a room. An event of `Kirin.Sse.follow` is written for each
  client anew, so it counts for each. A text under 4 KiB does not count.
- Of a file that is read from the disk while it is sent, the next 64 KiB count. With HTTP/2 a
  client can ask for a hundred files at once. They are read in turns, so as long as it takes
  what it gets, only a few of them have something in the memory.
- Of a [stream](#streams-and-downloads), what its function has given to `send` counts.
- One text that is longer than a half of `max_unsent` is sent like any other, but until its
  client has taken it, all others have to be quick. With all of `max_unsent` they get a 503.
  A program that returns such texts needs a higher number, or better a stream.
- Who takes 64 KiB in time may go on, however long the whole response lasts. So a few clients
  that read slowly can keep large texts in the memory for minutes. A stream does not have
  that problem either.
- `limits.write = infinity` is for ever, also when there is too much to do.
- 256 MiB fit a program that has a gigabyte or more. With less memory, choose less.

### Open Files

The system gives a program a number of descriptors, often 1,024. `ulimit -n` shows how many. A
connection needs one, and so does each file of more than 64 KiB that is on its way from the
disk, which can be a hundred for a client with HTTP/2. When there are none left, the server
takes no new clients for a second (`kirin_accept_errors_total` counts that), and a file that
cannot be opened is a 500.

So the number has to be higher than `max_connections`, with room for files, databases and
requests to others: `LimitNOFILE=65536` for systemd, `--ulimit nofile=65536` for Docker. On
macOS a program cannot wait for more than 10,240 descriptors, whatever `ulimit -n` says.

### A Disk That Hangs

A disk in the network can stop answering. kirin reads, writes and closes files in threads, so
pages that need no file go on. At most 64 calls have a thread at the same time, because the
system does not give endless ones. While all of them hang, a request that needs a file waits in
line, and gets a 504 when the [time of its handler](#limits) is over. A download that has begun
stands still. The requests of those 64 have to wait for the disk: nothing can end such a call.

When a client leaves, its file is closed, which can take as long. There are 64 more threads for
that, and nobody waits in line for them: while they all hang, a request ends, and its file is
closed later. A server that [stops](#stopping) goes on without what still hangs after a second.

### What happens when something fails

- A handler that raises is answered with 500, and one that takes too long with
  504. The exception goes to the log. [Error Responses](#error-responses) says what
  the middlewares around the handler see.
- When the client closes the connection, or gives up a request with HTTP/2, the
  handler is cancelled, usually within a second. Work that must go on belongs in
  `Kirin.Request.background`.
- Work of `Request.fork` goes on when the handler has returned, and is cancelled
  when the response has been sent or the client has left. What it raises is in its
  promise. With HTTP/1.1 the next request on the connection waits until it has ended,
  so it should end soon after that.
- When a streamed body fails after its first bytes, the connection is cut, or with
  HTTP/2 the stream, so that the client sees a failed transfer.

---

## Logs, Metrics and Traces

What the one who runs a server sees of it. All of it is told by the server itself, so
there is no middleware to add, and no order to remember.

### Log

There is a line about each request when it is over, on standard error. A terminal gets
text, and everything else JSON:

```text
2026-12-26T09:30:00.123Z INFO  GET /users/42 200 3.2ms 512B 203.0.113.7 request=0b2f5c1d9e4a47c08f6d3b7a1c5e9f24
2026-12-26T09:31:15.004Z INFO  GET /news 200 75.0s 18240B 203.0.113.7, the client left request=6a1e...
```

```json
{"timestamp":"2026-12-26T09:30:00.123Z","level":"INFO","message":"GET /users/42 200 3.2ms 512B 203.0.113.7","context":{"method":"GET","path":"/users/42","protocol":"HTTP/2","route":"/users/:id","status":200,"seconds":0.0032,"sent":512,"client":"203.0.113.7","ending":"whole"},"request_id":"0b2f5c1d9e4a47c08f6d3b7a1c5e9f24"}
```

The time goes from the first byte of the request to the last one of the response, and the
size is all that was sent. A stream has its line at its end, and so has a WebSocket. A
request that no handler has seen, because it could not be read, has one as well.

The query is not there, because it can hold what does not belong into a log. The path is
there as it was asked for, so for a route such as `/reset/:token` it has the token.
`on_finished`, below, can leave such a request out. The metrics have only the route.

The application writes into the same log:

```ocaml
Kirin.Logger.info "Signed up" ~ctx:[ ("user", `Int 42) ]
```

Every line that is written while a request is served has its id: in a view, in the function
of a stream, in `Request.fork` and `Request.background`. The response has it as
`X-Request-Id`, so somebody who reports a problem can name it. `Request.id req` is random,
or it is the one that a [proxy](#behind-a-proxy) has given.

What a handler raises is there as an error. OCaml does not record where that was, unless the
program asks for it. Then the log says it too, in all `domains` of the server:

```ocaml
let () = Printexc.record_backtrace true
```

Before OCaml 5.5, a domain that the program starts itself has to ask for it again.

A message is one line, whatever a client has put into it. No request waits for the one who
reads the log. When 8 MiB wait for them, lines are left out, and a line says how many. That
is so while a server runs. A program without one, or with `Kirin_grpc.Server.serve`, calls
`Kirin.Logger.start sw` for it.

The lines are written by threads of their own, a few milliseconds later. A program that ends
writes the rest first, unless nobody takes them for a second. One that is killed with
`SIGKILL` loses the last lines.

```ocaml
let () = Kirin.Logger.configure ~format:`Json ~min_level:Warn ()
```

Some platforms take standard output for the log and standard error for what is wrong:
`configure ~output:stdout ~errors:stderr`. Neither of the two waits for the one who reads the
other.

`on_finished` in the configuration of the server decides about the lines for requests. It
gets each one as a value:

```ocaml
(* No line when the load balancer asks whether the server is alive. *)
let on_finished (request : Kirin.Finished.t) =
  if request.route <> Some "/live" then Kirin.Logger.finished request

let config = { Kirin.default_config with on_finished }
```

A program that has a logger already gets all entries as values, those of Kirin too. Kirin
itself writes nothing any more then, so the function keeps each of them:

<!-- with
module My_logger : sig val write : int -> string -> (string * Yojson.Safe.t) list -> unit end
module Alarm : sig val ring : ?request_id:string -> string -> unit end
-->
```ocaml
let () =
  Kirin.Logger.redirect (fun { level; message; context; request_id; _ } ->
    My_logger.write (severity_of level) message context;
    if level = Error then Alarm.ring ?request_id message)
```

Libraries that write with [`Logs`](https://erratique.ch/software/logs) come out in the same
log, unless the program has set a reporter for them.

### Metrics

`Kirin.Metrics` counts, and answers in the format of Prometheus:

```ocaml
let metrics = Kirin.Metrics.create ()

type payment = Paid | Refused

let payments =
  Kirin.Metrics.counter_by metrics "app_payments_total" ~help:"Payments."
    [ ("result", function Paid -> "paid" | Refused -> "refused") ]

let pay _req =
  Kirin.Metrics.inc payments Paid;
  Kirin.text "Thank you"

let routes = [ Kirin.post "/pay" pay; Kirin.get "/metrics" (Kirin.Metrics.handler metrics) ]

let () =
  Kirin.start ~config:{ Kirin.default_config with metrics = Some metrics }
  @@ Kirin.router routes
```

| | |
|---|---|
| `counter`, `inc` | What only goes up. The name ends in `_total`. |
| `gauge`, `set`, `add` | What goes up and down |
| `histogram`, `observe`, `time` | How values are distributed, such as the time that something takes |
| `counter_by`, `gauge_by`, `histogram_by` | The same, split by labels |
| `counter_of`, `gauge_of` | A number that somebody has already, such as the length of a queue |
| `info` | A text, such as the version of the program |

Each combination of labels is a series of its own, which takes memory here and in Prometheus
as long as the program runs. So the values of a label come from the program and not from a
client: a function makes them out of a value of the program.

With `metrics` in its configuration, a server has these:

| Name | |
|---|---|
| `http_server_request_duration_seconds` | A histogram of the requests that are over, by `http_request_method`, `http_route`, `http_response_status_code` and `error_type`. A stream is in here with all of its time. |
| `http_server_active_requests`, `kirin_requests_limit` | Requests that are not over, and `max_requests` |
| `kirin_unsent_responses`, `kirin_unsent_response_bytes`, `kirin_unsent_response_limit_bytes` | Responses that wait for their clients, how much that is, and `max_unsent` |
| `kirin_requests_refused_total` | Requests that got a 503 because one of these two limits was reached, by `reason`: `requests` or `unsent` |
| `kirin_active_connections`, `kirin_connections_total` | Connections that are open, and all so far |
| `kirin_connections_limit`, `kirin_connections_limit_reached_total` | `max_connections`, and how often so many were open |
| `kirin_accept_errors_total` | Connections that could not be accepted, by `error_type` |
| `kirin_tls_failures_total` | Connections that ended before there was TLS, by `error_type` |
| `kirin_upgraded_connections`, `kirin_event_streams`, `kirin_background_tasks` | What is going on for longer |
| `kirin_log_lines_lost_total`, `kirin_spans_lost_total` | Lines of the log, and spans of traces, that nobody has taken in time |
| `process_*`, `ocaml_gc_*` | Memory, CPU time and descriptors of the program |

The names are those of [OpenTelemetry](https://opentelemetry.io/docs/specs/semconv/http/http-metrics/)
where it has one. These numbers tell a lot about a program, so `/metrics` should not be open
to everybody.

They are the numbers of one process. All its `domains` count together, but each worker of
`Kirin.Cluster` counts for itself and needs [a port of its own](#several-processes) for
`/metrics`.

### Traces

A trace says what a program has done for a request, in which order and for how long. It goes
on when one program asks another one.

<!-- with
type order = { id : int }
module Mail : sig val send : order -> unit end
-->
```ocaml
let send_mail order =
  Kirin.Trace.span "send mail" ~attributes:[ ("order.id", `Int order.id) ] (fun () ->
    Mail.send order)

(* For a look at the spans on your own machine *)
let export ~env spans =
  let json = Kirin.Trace.otlp spans ~resource:[ ("service.name", `String "shop") ] in
  Eio.Flow.copy_string (Yojson.Safe.to_string json ^ "\n") (Eio.Stdenv.stdout env)

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let tracer = Some (Kirin.Trace.create (export ~env)) in
  Kirin.run ~sw ~env ~config:{ Kirin.default_config with tracer } @@ Kirin.router routes
```

The server makes a span for each request, and `Kirin.Trace.span` one for a part of it. It
finds by itself what it is a part of, wherever the code runs that belongs to the request. The
lines of the log have the id of the trace.

`export` gets the spans that are over, every 5 seconds or as soon as there are 512, and may
take its time: no request waits for it, as long as it waits with functions of Eio.
`print_endline` would hold up the server until somebody reads. `Trace.otlp` makes what a
[collector](https://opentelemetry.io/docs/collector/) of OpenTelemetry takes, as the body of
a POST to `/v1/traces`, or as a line of a file. With the [HTTP client](#http-client) of Kirin:

```ocaml
module Client = Kirin_client

let export client spans =
  let json = Kirin.Trace.otlp spans ~resource:[ ("service.name", `String "shop") ] in
  match
    Client.post client "http://localhost:4318/v1/traces" ~body:(Client.json json) ~retries:2
  with
  | Ok { status = `OK; _ } -> ()
  | Ok { status; _ } -> failwith ("the collector says " ^ Http.Status.to_string status)
  | Error error -> failwith ("no collector: " ^ Client.Error.to_string error)
```

When `export` raises, its spans are lost, and the log says why.

The span of a request is over when its response is out. Work of `Request.background` that
goes on after that belongs into a span of its own.

Another program goes on with the trace when it gets the headers for that:

<!-- with
module Http_client : sig val get : string -> headers:(string * string) list -> string end
-->
```ocaml
let ask_for_the_price item =
  Kirin.Trace.span "GET /prices/:item" ~kind:Client (fun () ->
    Http_client.get ("https://prices.internal/prices/" ^ item) ~headers:(Kirin.Trace.headers ()))
```

When a request has such headers itself (`traceparent`, [W3C Trace
Context](https://www.w3.org/TR/trace-context-2/)), its trace goes on here. Whoever has begun a
trace decides whether it is kept. Of those that begin here, `create ~sample:0.1` keeps a
tenth.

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

  (* Who asks, and for which site, see Behind a Proxy *)
  val client : t -> Ip.t option
  val scheme : t -> [ `Http | `Https ] option
  val host : t -> string option             (* with the port, unless it is the usual one *)
  val peer : t -> Eio.Net.Sockaddr.stream   (* the other end of the connection *)
end
```

`make` is for tests, a request without a connection:

```ocaml
let answer = handler (Kirin.Request.make `POST "/users?page=2" ~body:{|{"name":"a"}|})
```

### Path Parameters

```ocaml
(** What [:name] in the pattern of the route stands for *)
val param : string -> Request.t -> string

(** What the star at the end of the pattern stands for *)
val rest : Request.t -> string list
```

**Example:**
```ocaml
(* GET /users/J%C3%BCrgen *)
Kirin.get "/users/:name" (fun req ->
  let name = Kirin.param "name" req in          (* "Jürgen" *)
  Kirin.text ("Hello, " ^ name))

(* GET /assets/css/a%20b.css *)
Kirin.get "/assets/*" (fun req ->
  let segments = Kirin.rest req in              (* ["css"; "a b.css"] *)
  asset segments)
```

Both are decoded, so they can hold any character, also `<` and `/`. A parameter is
never empty. `param` raises `Invalid_argument` for a name that the pattern does not
have: that is a mistake in the program, and no client can bring it about.

### Query Parameters

```ocaml
(** Get the first value of a query parameter *)
val query : string -> Request.t -> string option
```

```ocaml
(** Get every value of a query parameter in the order sent, [] if not found *)
val Request.query_all : string -> Request.t -> string list
```

**Example:**
```ocaml
(* GET /search?q=hello&limit=10&tag=a,b&tag=c *)
let q = Kirin.query "q" req                   (* Some "hello" *)
let page = Kirin.query "page" req             (* None *)
let tags = Kirin.Request.query_all "tag" req  (* ["a,b"; "c"] *)
```

`Kirin.validated_query` reads numbers, defaults and lists, and answers a query
that does not fit: [Typed Input](#typed-input).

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

A page can have several forms. `Kirin.Request.preferred` looks at the header `Accept`: it is
the media type of a list that the client wants most, or `None` when it can use none of them.

```ocaml
let user req =
  let user = find_user req in
  match Kirin.Request.preferred [ "text/html"; "text/vcard" ] req with
  | Some "text/vcard" ->
    Kirin.data ~content_type:"text/vcard; charset=utf-8" (vcard_of user)
    |> Kirin.Response.add_header "vary" "accept"
  | Some _ -> Kirin.html (page_of user) |> Kirin.Response.add_header "vary" "accept"
  | None -> Kirin.problem `Not_acceptable
```

`Vary` tells caches that the response depends on this header.

### Body

```ocaml
(** Get raw body as string *)
val body : Request.t -> string

(** Parse body as JSON, whatever its Content-Type says: strict RFC 8259, at most 128
    levels deep *)
val json_body : Request.t -> (Yojson.Safe.t, Kirin.Json.error) result

(** Parse body as an HTML form: its fields in order, a repeated name once per value *)
val form_body : Request.t -> ((string * string) list, Kirin.Urlencoded.error) result
```

**Example:**
```ocaml
let raw = Kirin.body req

match Kirin.json_body req with
| Ok json -> save json
| Error e -> Kirin.bad_request ~detail:(Kirin.Json.error_message e) ()

match Kirin.form_body req with
| Ok form -> subscribe (List.assoc_opt "email" form)
| Error e ->
  Kirin.problem `Request_entity_too_large ~detail:(Kirin.Urlencoded.error_message e)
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

A request that does not fit is answered without the handler. The answer is a
[problem](#error-responses) with one more member:

```json
{"title": "Bad Request",
 "status": 400,
 "detail": "name is required (and more)",
 "errors": [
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
| `named "User" schema` | what `schema` accepts; a document says it once, with this name | `'a` |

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
val Input.json  : 'a Schema.t -> Request.t -> ('a, Input.error) result
val Input.query : 'a Schema.fields -> Request.t -> ('a, Input.error) result
val Input.form  : 'a Schema.fields -> Request.t -> ('a, Input.error) result
```

```ocaml
(* Values that you have already *)
val Schema.decode :
  ?max_errors:int -> 'a t -> Yojson.Safe.t -> ('a, Error.t list) result
val Schema.decode_pairs :
  ?max_errors:int -> ?files:(string * Multipart.file) list ->
  'a fields -> (string * string) list -> ('a, Error.t list) result
```

An error is `{ path : string list; code : Schema.Error.code }`, where `code` is a
closed variant such as `Too_long { max_length = 100 }`. `Schema.Error.message` is
the text for people, `Schema.Error.summary` one line about a list of errors, and
`Schema.Error.to_json` the list `errors` above.

A page for people shows the errors itself:

<!-- with
type user = { name : string }
-->
```ocaml
let submit req =
  match Kirin.Input.form user req with
  | Ok user -> Kirin.redirect ("/users/" ^ user.name)
  | Error (Invalid errors) -> Kirin.html ~status:`Bad_request (form_page ~errors)
  | Error error -> Kirin.Input.response error
```

### JSON

`validated` and `Input.json` take a body whose `Content-Type` is `application/json`, or a type
that ends in `+json`. Everything else gets 415, also a request without a type. A form on another
site can send a text that is JSON, with the cookies of a user, but it cannot say so. A handler
that reads `Kirin.json_body` itself asks `Kirin.Request.is_json` first.

### Forms

`Input.form` takes both kinds of form that browsers send, and answers 415 for
any other Content-Type. The schema of a field says how its text is read. `int`
takes decimal digits, `float` also a fraction and an exponent. `bool` takes
`true`, `1`, `yes`, `on` and `false`, `0`, `no`, `off`. Objects and `json` take
JSON text. `list` takes an item for each time that the name is there; with any
other schema a repeated name is an error. An empty list is a name that is not
there, in a query string too. So a list that may be empty needs a default, like
the `tags` above.

A script can send a part of a form as a `Blob`, which has a type and a file name.
JSON is read from it whatever the type is, and everything else when that is
`text/plain`.

A browser sends an empty text for an input that nobody filled in. So the empty
text counts as missing for an `optional_field` and for a field with a default.
With `nullable` it is the `null`, so a page that changes a record can tell what
to leave alone from what to clear:

```ocaml
(* None: not sent. Some None: emptied. Some (Some date): a new date. *)
let due = Kirin.Schema.(optional_field "due" (nullable (string ~format:`Date ())))
```

A form with files is in memory as a whole:

<!-- with type album = { title : string; photos : Kirin.Multipart.file list } -->
```ocaml
let album =
  Kirin.Schema.(
    let+ title = field "title" (string ~min_length:1 ())
    and+ photos = field "photos" (list ~min_items:1 ~max_items:10 file) in
    { title; photos })

let create_album = Kirin.validated_form album (fun { title; photos } _req ->
  save title photos;
  Kirin.redirect "/albums")

(* Of up to 50 MB, instead of the 10 MiB that the server allows by default *)
let create_large_album req =
  Kirin.Request.set_body_limit 50_000_000 req;
  create_album req
```

### JSON Schema

`Kirin.Schema.json_schema schema` is the declaration as JSON Schema 2020-12, the
dialect of OpenAPI 3.1. `field` and `optional_field` take a `~description` for
those who read it: people, or the language model that calls a tool of
[MCP](#model-context-protocol). Routes that are made with [`Kirin.Api`](#openapi) have
their schemas in an OpenAPI document.

---

## Response

### Response Type

`Kirin.Response` has the types:

<!-- interface of Response -->
```ocaml
type body =
  | String of string
  | Stream of { length : int option; write : streamed -> unit }  (* while it is sent *)
  | Upgrade of (upgraded -> unit)  (* the connection, for another protocol *)
  | Problem of Problem.t           (* an error whose text is not written yet *)

type t = { status : Http.Status.t; headers : Http.Header.t; body : body }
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

(** Everything else: a picture, a calendar, XML *)
val data : ?status:Http.Status.t -> content_type:string -> string -> Response.t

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
Kirin.data ~content_type:"image/svg+xml" logo
Kirin.empty `No_content
```

### XML

`Kirin.Xml` writes documents for search engines and feed readers. These give up at the
first mistake, so whatever is in a title, the document can be read: `&` and `<` are
escaped, and what XML cannot contain, such as a control character, becomes `U+FFFD`.

<!-- with
type article = { title : string; url : string; published : string; summary : string }
-->
```ocaml
open Kirin.Xml

(* https://www.sitemaps.org/protocol.html *)
let sitemap pages =
  let page (address, day) =
    el "url" [] [ el "loc" [] [ text address ]; el "lastmod" [] [ text day ] ]
  in
  document "urlset" [ "xmlns", "http://www.sitemaps.org/schemas/sitemap/0.9" ]
    (List.map page pages)

(* https://www.rssboard.org/rss-specification *)
let feed articles =
  let is name value = el name [] [ text value ] in
  (* [published] is like "Sun, 06 Nov 1994 08:49:37 GMT" *)
  let item article =
    el "item" []
      [ is "title" article.title; is "link" article.url; is "guid" article.url;
        is "pubDate" article.published; is "description" article.summary ]
  in
  document "rss" [ "version", "2.0" ]
    [ el "channel" []
        (is "title" "The News" :: is "link" "https://example.com/" :: is "description" "What is new"
         :: List.map item articles) ]

let routes =
  [ Kirin.get "/sitemap.xml" (fun _ ->
      Kirin.data ~content_type:"application/xml" (sitemap (load_pages ())));
    Kirin.get "/feed.xml" (fun _ ->
      Kirin.data ~content_type:"application/rss+xml" (feed (load_articles ()))) ]
```

A sitemap has at most 50,000 addresses. A site with more of them has several, and an
index with the element `sitemapindex`.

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

<!-- with
module Orders : sig
  type t
  val iter : Kirin_db.t -> (t -> unit) -> unit
  val to_csv : t -> string
end
-->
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

A handler says what is wrong, and not how that looks:

```ocaml
(** An error with a status from 400 *)
val problem :
  ?kind:string -> ?title:string -> ?detail:string ->
  ?members:(string * Yojson.Safe.t) list -> Http.Status.t -> Response.t

(** 404, 400 and 500 *)
val not_found : ?detail:string -> unit -> Response.t
val bad_request : ?detail:string -> unit -> Response.t
val server_error : ?detail:string -> unit -> Response.t

(** Middleware: writes the text of all errors inside *)
val on_problem : (Request.t -> Http.Status.t -> Problem.t -> Response.t) -> middleware
```

| | |
|---|---|
| `detail` | For people: what is wrong with this request. The client sees it. |
| `title` | A few words for the kind of problem, by default those of the status |
| `kind` | A URI for programs that treat this kind in a special way: `"type"` in the JSON |
| `members` | More for programs |

**Example:**
```ocaml
let reserve req =
  match reserve_seat (Kirin.param "id" req) with
  | Ok seat -> Kirin.json (seat_to_json seat)
  | Error `Taken ->
    Kirin.problem `Conflict ~detail:"Somebody else has this seat."
      ~members:[ ("free", `List (free_seats ())) ]
```

The text is written by the nearest `on_problem` around the handler. Without one,
the server writes a small page for a browser and JSON for all others, as RFC 9457
describes it (`application/problem+json`). It goes by the `Accept` header.

```json
{"title": "Conflict", "status": 409, "detail": "Somebody else has this seat.", "free": []}
```

<!-- with
module Layout : sig val page : Kirin.Request.t -> title:string -> string end
-->
```ocaml
(* Pages for the site, JSON below /api *)
let page req status problem =
  Kirin.html (Layout.page req ~title:(Kirin.Problem.title ~status problem))

let as_json _req status problem =
  Kirin.json (Kirin.Problem.to_json ~status problem)

let app =
  Kirin.on_problem page
  @@ Kirin.router (Kirin.scope "/api" [ Kirin.on_problem as_json ] api @ pages)
```

The status of the response stays that of the problem, whatever the page has, and
headers such as `Allow` and `Retry-After` stay as well.

The errors that Kirin makes go the same way, so an application has one place for
all of them:

| Status | When |
|---|---|
| 400, 413, 415 | Typed input that does not fit, forms and uploads that cannot be read |
| 400, 408, 413 | A body that is malformed or cut short, does not arrive, is too long |
| 404, 405 | No route for the path, or for the method, and no such file |
| 412, 416 | The client has another version than the one that is there, or wants a part behind the end |
| 401, 403 | [`Auth.require`](#access) refuses somebody |
| 403 | [`Cross_origin.protect`](#requests-from-other-sites) refuses a request |
| 421 | [`hosts`](#host-names): the request is for another server |
| 429 | `rate_limit` |
| 503 | The store of the [sessions](#sessions) cannot answer |
| 400, 403, 426 | A WebSocket handshake that is refused |
| 500 | A handler or a middleware raised |
| 504 | The handler took longer than its time |

An exception goes through the middlewares as it is: a transaction around the
handler is rolled back, and a cache keeps nothing. In the end it becomes a response,
once, and its text goes to the log only. The middlewares of Kirin that add something
to a response get this one as well, so CORS headers are there.
[One of your own](#custom-middleware) does that with `on_response`.

An application can answer for exceptions of its own:

<!-- with
exception Out_of_stock
module Alarm : sig val ring : exn -> unit end
-->
```ocaml
let on_exception req exn backtrace =
  match exn with
  | Out_of_stock -> Kirin.problem `Conflict ~detail:"There is none left."
  | exn ->
    Alarm.ring exn;
    Kirin.Router.on_exception req exn backtrace

let app = Kirin.router ~on_exception routes
```

A test calls the handler of the application like any other function, and gets the
exception too. `Kirin.Server.answer app req` is what a client gets, see
[Testing](#testing).

### Redirects

```ocaml
(** Sends the client to another address *)
val redirect : ?status:Response.redirection -> string -> Response.t

(** The same for a path of this site. Anything else leads to [default] *)
val redirect_local : ?status:Response.redirection -> default:string -> string option -> Response.t
```

**Example:**
```ocaml
Kirin.redirect "/dashboard"
Kirin.redirect ~status:`Permanent_redirect "/new-address"
Kirin.redirect_local ~default:"/" (Kirin.query "next" req)
```

| `status` | What the client does |
|---|---|
| `` `See_other `` (303), the default | Gets the address with GET, whatever it has done here. This is right after a form. |
| `` `Temporary_redirect `` (307) | Sends the same request again over there, with its method and its body |
| `` `Permanent_redirect `` (308) | The same, and remembers it. Browsers do not ask here again, unless a `Cache-Control` says so. |
| `` `Found `` (302), `` `Moved_permanently `` (301) | Older. Browsers make a GET of a POST, and repeat every other method: after a DELETE, the next page gets a DELETE, too. |

What no address can contain, such as a space or `가`, is percent-encoded. A `%` stays as it
is, so an address that is encoded already does not change.

Use `redirect_local` for an address that came with the request. With `redirect`, a link to
`/login?next=https://evil.example` would lead people from this site to the other one.
Browsers read `//evil.example` and `/\evil.example` in the same way.

### Headers and Status

```ocaml
(** This one header, whatever the response had before under that name *)
val set_header : string -> string -> Response.t -> Response.t

(** One more header, for the few that may be there several times *)
val add_header : string -> string -> Response.t -> Response.t

(** The same response with another status *)
val with_status : Http.Status.t -> Response.t -> Response.t
```

**Example:**
```ocaml
Kirin.json ~status:`Created user
|> Kirin.set_header "Location" "/users/42"
|> Kirin.add_header "Vary" "Accept-Language"
```

`Vary`, `Link` and `Set-Cookie` may be there several times. Of a header such as `Content-Type`
or `Cache-Control` there has to be one: with two of them, each client takes another one.

### Pages and Parts of Pages

```ocaml
(** A page that is made with Kirin.Html, with the doctype *)
val page : ?status:Http.Status.t -> Html.t -> Response.t

(** A part of a page, for a script that puts it into one *)
val fragment : ?status:Http.Status.t -> Html.t -> Response.t
```

A fragment has no doctype, and `X-Robots-Tag: noindex`, so that search engines show the page
and not the part. [HTML](#html) has examples.

### Response Inspection

<!-- interface of Response -->
```ocaml
(* In Kirin.Response *)

val status : t -> Http.Status.t
val status_code : t -> int

(** The header with this name, and the last one if there are several *)
val header : string -> t -> string option

(** A text, a stream, an upgrade or a problem *)
val body : t -> body

(** The whole body as one text, for tests. A problem is JSON *)
val body_to_string : t -> string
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

### Route Patterns

| Pattern | Path | |
|---|---|---|
| `/users/new` | `/users/new` | |
| `/users/:id` | `/users/123` | `param "id"` is `"123"` |
| `/users/:id/posts/:post` | `/users/1/posts/5` | |
| `/files/*` | `/files/2027/a.pdf` | `rest` is `["2027"; "a.pdf"]` |
| `/files/*` | `/files/` | `rest` is `[""]` |

A pattern is compared with the decoded path, so write the characters themselves:
`/café`, not `/caf%C3%A9`.

When several patterns fit, the most specific one is taken, whatever the order of
the routes: from left to right, a segment that is there word for word goes before a
parameter, and a parameter before the star. Only patterns that have the method
count: with `GET /users/new` and `POST /users/:id`, a `POST /users/new` goes to the
second one.

These stop the program when it starts (`Invalid_argument`):

- two routes for the same requests, such as `/users/:id` and `/users/:name`
- a pattern without a slash at the beginning, with a star that is not its last
  segment, or with a parameter that is only a part of a segment (`/:name.json`)

### Router

```ocaml
(** A handler that finds the route for a request *)
val router :
  ?on_exception:(Request.t -> exn -> Printexc.raw_backtrace -> Response.t) ->
  route list -> handler
```

What the router answers itself:

| Request | Answer |
|---|---|
| HEAD | what the handler for GET returns, without the body |
| OPTIONS | 204 with the methods in `Allow` |
| a method that the path does not have | 405 with `Allow` |
| `/users/` when only `/users` has a route, or the other way round | 308 to the right path, with the query |
| any other path | 404 |

`Kirin.head` and `Kirin.options` are there for routes that need something else.
[Error Responses](#error-responses) says how the errors look, and `~on_exception`
is described there too.

### Scoped Routes

```ocaml
(** Routes below a prefix, and middlewares for everything there *)
val scope : string -> middleware list -> route list -> route list

(** Middlewares for these routes *)
val through : middleware list -> route list -> route list
```

**Example:**
```ocaml
let admin =
  Kirin.scope "/admin" [ only_for_admins ]
    (Kirin.get "/" dashboard                    (* /admin *)
     :: Kirin.get "/users/:id" user             (* /admin/users/7 *)
     :: Kirin.through [ Kirin.time_limit 120. ] [ Kirin.get "/report" report ])

let app = Kirin.router (Kirin.get "/" home :: admin)
```

- The paths below the prefix belong to the scope and go through the middlewares, the
  first one outermost. This is so for a path without a route as well: nobody who is
  not an admin learns which pages there are.
- A route outside, such as `/*` with a page for all other paths, gets none of these
  paths. For that its own pattern has to begin with the prefix, as in
  `Kirin.get "/admin/login" login`, or to be more specific: next to a scope for
  `/:shop`, there can be a route for `/about/us`.
- When a path is below the prefixes of two scopes, it belongs to the more specific
  one. Of two with the same prefix, the first one answers for what is not for one
  route.
- A prefix can have parameters: with `scope "/shops/:shop" [ load_shop ]`, the
  middleware reads `Kirin.param "shop"`. The parameters of a route are not there on
  a path without a route, and `param` then ends in a 404. A middleware that needs
  one belongs into `through`.
- `scope` and `through` apply their middlewares once. What a middleware makes before
  it gets a request, such as the counters of a limiter, is there once for all routes
  of the group.

`Kirin.Request.route req` is the pattern that was found, such as `/admin/users/:id`.
A middleware around the router sees it when the handler has returned or raised. It
is the name to count requests by: the number of paths has no limit, the number of
patterns has.

---

## OpenAPI

`Kirin.Api` makes routes that say what they read and what they answer. One declaration
reads the request, gives its values to the handler, and becomes a part of an OpenAPI 3.1
document. So the document asks for what the server accepts.

<!-- with module Users : sig val rename : int -> string -> 'user option end -->
```ocaml
module Api = Kirin.Api
module Schema = Kirin.Schema

type user = { id : int; name : string }

let user =
  Schema.(
    named "User"
      (obj
         (let+ id = field "id" (int ())
          and+ name = field "name" (string ()) in
          { id; name })))

let rename =
  Api.put "/users/:id" ~summary:"Gives a user another name"
    Api.(
      let+ id = path Schema.(field "id" (int ~minimum:1 ()))
      and+ name = json Schema.(obj (field "name" (string ~max_length:100 ()))) in
      (id, name))
    ~answers:[ Api.answer `OK user; Api.problem `Not_found ]
    (fun (id, name) _req ->
      match Users.rename id name with
      | Some { id; name } -> Kirin.json (`Assoc [ ("id", `Int id); ("name", `String name) ])
      | None -> Kirin.not_found ())

let routes = [ rename; Kirin.get "/" home ]

let app =
  Kirin.router
    (Kirin.get "/openapi.json" (Api.document ~title:"Users" ~version:"1" routes) :: routes)
```

- `rename` is a route like all others. It goes into `router`, `scope` and `through`, next to
  routes that say nothing. Those are not in the document.
- `Api.document` needs the list that the router gets. So it knows the prefixes of scopes.
- Everybody who can read the document sees all of these routes, also those for admins. When
  that is not for everybody, its handler needs a check like any other, as in
  `Auth.require admin (fun _admin -> document)`.
- A declaration that cannot be right stops the program when it starts
  (`Invalid_argument`), and the text names the route. Examples are a parameter of the
  pattern that nothing reads, a GET with a body, and two routes with the same id.
- Programs that make a client out of the document name its functions by the ids. The one
  above is `put_users_by_id`, unless the route has an `~id`. `/blog/posts` and `/blog-posts`
  have the same one, so one of the two needs an `~id`.

`examples/api` is a whole program.

### What a Route Reads

| Input | Gives |
|---|---|
| `Api.path fields` | the parameters of the pattern: all of them, and no others |
| `Api.query fields` | the query string |
| `Api.header fields` | header fields |
| `Api.json schema` | the body as JSON |
| `Api.form fields` | the body as a form, also with files |
| `Auth.input check` | who sends the request, see [Access](#access) |
| `Api.custom rule` | what `rule` finds, such as the shop that a host name belongs to |
| `Api.nothing` | `()` |

`let+` and `and+` make one input of several. They are read in the order in which they are
written, so ask first who it is. The first one that does not fit answers, and the handler
does not run. The answer has everything that is wrong with this input, as in
[Typed Input](#typed-input). This is so for an id that cannot be one as well: it gets a 400,
not a 404.

The document does not know what the middlewares around a route ask for, nor what a
`Schema.map` checks. When it should say that a route is only for some people, use
`Auth.input` instead of a middleware.

### What a Route Answers

| Answer | |
|---|---|
| ``Api.answer `OK schema`` | JSON |
| ``Api.empty `No_content`` | no body |
| ``Api.data `OK ~content_type:"text/csv"`` | anything else |
| ``Api.problem `Conflict`` | an [error](#error-responses) that a reader should know about. The document says for each route that there can be others |

Kirin answers a request that does not fit before the handler runs. So a status from 400 on
that is declared as something else than a problem can still come with one. The document has
both.

The server does not compare what a handler returns with this list. Tests do. With such a
function around the router, every request of a test checks the document:

<!-- with module Api = Kirin.Api -->
```ocaml
let as_declared handler req =
  let response = handler req in
  Option.iter failwith (Api.differs routes req response);
  response

let app = as_declared (Kirin.router routes)
```

`Api.differs` needs the list that the router gets, too. It has nothing to say about a route
that is not in its list, and without the prefix of its scope a route is another one.

### A Page for People

Swagger UI, Redoc, Scalar and others show an OpenAPI document. Kirin brings none of them:
it would be a large program of somebody else on your site, in a version that you have not
chosen. This is a route with Swagger UI:

<!-- with module Api = Kirin.Api -->
```ocaml
let viewer = "https://unpkg.com/swagger-ui-dist@5.36.0"
let start_viewer = {|SwaggerUIBundle({ url: "/openapi.json", dom_id: "#api" })|}

let page =
  Printf.sprintf
    {|<!doctype html>
<html lang="en">
<meta charset="utf-8">
<meta name="viewport" content="width=device-width">
<title>Users</title>
<link rel="stylesheet" href="%s/swagger-ui.css" crossorigin
  integrity="sha384-z/AtSaOHGn5MJ5auAHXUypohywlIWLBZo1jeGmhdpVIbCnFhxAH92cwdV41oyINc">
<div id="api"></div>
<script src="%s/swagger-ui-bundle.js" crossorigin
  integrity="sha384-fUpRgC19yPykTqzdrUbdAg8NTiu16NEKf9U12J+IJWCg8/1mEI8f2+PEIz60Wyd+"></script>
<script>%s</script>|}
    viewer viewer start_viewer

let policy =
  String.concat "; "
    [
      "default-src 'none'";
      Printf.sprintf "script-src %s/ %s" viewer (Kirin.Security_headers.script_hash start_viewer);
      Printf.sprintf "style-src %s/" viewer;
      "img-src 'self' data:";
      "connect-src 'self'";
      "frame-ancestors 'none'";
    ]

let show_api _req = Kirin.html page |> Kirin.set_header "content-security-policy" policy

let app =
  Kirin.router
    (Kirin.get "/api" show_api
     :: Kirin.get "/openapi.json" (Api.document ~title:"Users" ~version:"1" routes)
     :: routes)
```

A browser takes the two files only when they have the hashes in `integrity`. Another
version has others:

```sh
curl -s https://unpkg.com/swagger-ui-dist@5.36.0/swagger-ui.css |
  openssl dgst -sha384 -binary | openssl base64 -A
```

What the policy allows:

| | |
|---|---|
| `script-src` | the script of the viewer, and the line that starts it, by its hash |
| `style-src` | the style sheet of the viewer |
| `img-src` | the icon of your site, and small pictures that are in the style sheet itself |
| `connect-src 'self'` | the document, and the requests that a reader tries out |
| `frame-ancestors 'none'` | no frame in another page. `Kirin.security_headers` leaves this to a page with a policy of its own |

A viewer on another origin can read the document only when there is a
[`Kirin.cors`](#cors) around its route that lets it, and try out only the routes that do
the same.

In a `multipart/form-data` form, Swagger UI 5.36.0 sends a list of anything but files as one
part, where OpenAPI has a part for each item. A route with such a list cannot be tried out
there.

---

## Middleware

### Built-in Middleware

```ocaml
(** Who asks, when there are proxies in front, see Behind a Proxy *)
val behind_proxies :
  ?client:string -> ?scheme:string -> ?host:string -> ?id:string -> string list -> middleware

(** One address for a site, see Behind a Proxy *)
val canonical : ?from:string list -> string -> middleware

(** The host names that the server answers to, see Host Names *)
val hosts : string list -> middleware

(** Pages of other sites that may read responses, see CORS *)
val cors :
  ?credentials:bool -> ?expose:string list -> ?max_age:float ->
  [ `Only of string list | `Any ] -> middleware

(** What browsers should not do, see Security Headers *)
val security_headers :
  ?frames:[ `Same_origin | `Nobody | `Only of string list | `Anybody ] ->
  ?csp:string -> ?https_for:float -> middleware

(** Changes every response, see Custom Middleware *)
val on_response : (Request.t -> Response.t -> Response.t) -> middleware

(** How errors look, see Error Responses *)
val on_problem : (Request.t -> Http.Status.t -> Problem.t -> Response.t) -> middleware

(** How many seconds the handlers inside have *)
val time_limit : float -> middleware

(** What code deep in a view can ask for, see Values for Views *)
val provide : 'a Eio.Fiber.key -> (Request.t -> 'a) -> middleware

(** Compose middlewares into pipeline *)
val pipeline : middleware list -> middleware
```

### Behind a Proxy

Behind nginx, a load balancer or a CDN, all connections come from the proxy. It writes
into header fields who has asked it. A client can write the same fields, so they count
only when the connection comes from an address that the program has named:

```ocaml
val behind_proxies :
  ?client:string ->   (* X-Forwarded-For *)
  ?scheme:string ->   (* X-Forwarded-Proto *)
  ?host:string ->     (* none: Host is taken as it is *)
  ?id:string ->       (* none: the id of a request is random *)
  string list -> middleware
```

```ocaml
(* nginx on the same machine. It sets X-Request-Id, see below *)
Kirin.behind_proxies ~id:"X-Request-Id" [ "127.0.0.1"; "::1" ]

(* A load balancer in a private network, with a CDN in front of it *)
Kirin.behind_proxies ([ "10.0.0.0/8" ] @ addresses_of_the_cdn)

(* A Cloudflare Tunnel that ends on the same machine *)
Kirin.behind_proxies ~client:"CF-Connecting-IP" ~id:"CF-Ray" [ "127.0.0.1"; "::1" ]

(* The external load balancer of Google Cloud, which adds its own address too *)
Kirin.behind_proxies (address_of_the_load_balancer :: addresses_of_its_front_ends)
```

In a container, a proxy on the host does not have the address 127.0.0.1, but that of the
bridge. The first request that has `X-Forwarded-For`, and comes from an address that is
not named, writes a warning with this address into the log.

Put it around everything that asks for one of these:

| | Without `behind_proxies` | Behind a proxy that is named |
|---|---|---|
| `Request.client` | the address of the connection | the address that the last proxy in the list has seen |
| `Request.scheme` | `` Some `Https `` when the server has TLS itself, or else `None`: it cannot know | `` Some `Https `` or `` Some `Http `` |
| `Request.host` | the `Host` of the request | the same, or the field given as `~host` |
| `Request.id` | random | the same, or the field given as `~id` |

`X-Forwarded-For` is a list, and every proxy adds at its end the address that has asked
it. It is read from there, as long as the address belongs to a proxy in the list.
Entries further to the left are what a client has sent, and are ignored. A request that
comes from another address, past the proxies, counts as it is. The field `Forwarded` of
RFC 7239 is not read.

A load balancer can add more than who has asked it: that of Google Cloud [adds its own
address after that of the client](https://docs.cloud.google.com/load-balancing/docs/https#x-forwarded-for_header).
When this address is not named, it counts as the only client there is.

Some things have to be right outside of the program:

- A proxy that clients can reach writes each of the fields itself, or removes it. nginx
  passes on what its configuration does not name, so it needs all of these lines:
  ```nginx
  proxy_set_header Host $http_host;
  proxy_set_header X-Forwarded-For $proxy_add_x_forwarded_for;
  proxy_set_header X-Forwarded-Proto $scheme;
  proxy_set_header X-Request-Id $request_id;  # for ~id:"X-Request-Id"
  ```
- Name a field as `~id` only when the proxy writes it. nginx without the last line, Cloudflare
  and others pass on the `X-Request-Id` of a client, who could give all of its requests the
  same id, or that of somebody else.
- Behind another proxy, `$scheme` is not what the client used, but what that proxy did.
  With a CDN that speaks HTTP to nginx, all clients would seem to do without HTTPS, and
  `canonical` would send them around in a circle. There, nginx has to pass on what the
  CDN has written:
  ```nginx
  proxy_set_header X-Forwarded-Proto $http_x_forwarded_proto;
  ```
- With a CDN, the server cannot be reached past your part of it. Its addresses serve all
  its customers, and [any of them can send requests from
  there](https://developers.cloudflare.com/fundamentals/reference/http-headers/#trust-visitor-ip-headers).
  A tunnel, or a certificate that the CDN shows to your proxy, keeps them out.

```ocaml
(** Sends everybody to one address, with a 308 *)
val canonical : ?from:string list -> string -> middleware
```

```ocaml
let () = Kirin.start
  @@ Kirin.behind_proxies [ "10.0.0.0/8" ]
  @@ Kirin.canonical "https://example.com" ~from:[ "www.example.com"; "example.org" ]
  @@ Kirin.router routes
```

Who asks for `http://example.com/a?b`, or for `www.example.com/a?b`, is sent to
`https://example.com/a?b`. A browser asks again each time, so nobody is left with an
answer of yesterday. Requests for a host that is not named here are answered as they are,
because a health check asks for the address of the machine.

### Host Names

A client says in `Host` which server it means, and it can say anything. `hosts` lets the
server answer to its own names alone:

```ocaml
(* A tool for the machine that it runs on *)
let () = Kirin.start @@ Kirin.hosts [ "localhost" ] @@ Kirin.router routes

(* A site. The health check of its load balancer asks for the address of the machine *)
let app =
  Kirin.router
    (Kirin.Health.routes health
     @ Kirin.through [ Kirin.hosts [ "example.com"; "www.example.com" ] ] routes)
```

`"localhost"` also stands for `127.0.0.1` and `[::1]`. The port does not count. A request
for another host gets a 421, and its line in the log has the host. Behind a proxy that
writes the host into a field of its own, `hosts` belongs inside of `behind_proxies`.

A server that asks nobody who they are needs this, also when it listens on `127.0.0.1`
only. A page of somebody else can reach it through the browser of whoever looks at that
page: its host name leads to `127.0.0.1` a moment after the page was loaded ([DNS
rebinding](https://en.wikipedia.org/wiki/DNS_rebinding)). For the browser the server is
then the site of the page, so neither [`cors`](#cors) nor
[`Cross_origin.protect`](#requests-from-other-sites) nor the origins of a
[WebSocket](#websocket) stop it.

### Values for Views

A view that needs to know who is logged in, or the language of the page, would get it
through every function on the way there. `provide` puts it next to the request instead:

```ocaml
let language : string Eio.Fiber.key = Eio.Fiber.create_key ()

(* Deep in a view *)
let greeting () =
  match Eio.Fiber.get language with
  | Some "ko" -> "안녕하세요"
  | Some _ | None -> "Hello"

let language_of req = Option.value (Kirin.query "lang" req) ~default:"en"
let app = Kirin.provide language language_of @@ Kirin.router routes
```

The value is there in handlers, in the function of a stream or an upgrade, in
`Request.fork` and in `Request.background`. In another domain it is there inside of
[`Kirin.Owner`](#several-domains) only.
`Eio.Fiber.get` works only inside of an event loop, so a test of `greeting` needs one.

### CORS

A browser lets a page read only what comes from its own origin. `cors` names the pages of
other origins that may read the responses of this server:

```ocaml
let () = Kirin.start
  @@ Kirin.cors ~credentials:true (`Only [ "https://app.example.com" ])
  @@ log_in
  @@ Kirin.router (api @ Kirin.scope "/public" [ Kirin.cors `Any ] public)
```

| | |
|---|---|
| `` `Only origins`` | Pages from these. A port belongs to it, if it is not the usual one |
| `` `Any`` | All pages, without the cookies of the user |
| `~credentials:true` | A page may send the cookies of its user along. A page of another site also needs `SameSite=None` in the cookie |
| `~expose` | Header fields of a response that a page may read, such as `[ "x-total" ]` |
| `~max_age` | How many seconds a browser keeps the permission to send something, 7200 unless given |

Before a page sends something that no form can send, such as a `DELETE` or a body with the
type `application/json`, its browser asks the server. `cors` answers this question itself,
and the handlers inside do not see it. It comes without cookies, so put `cors` around the
middleware that wants to know who is there. The page may use the method and the header
fields that it asks for; what a route does not have, the router answers with a 405.

`cors` keeps no request away. A page that is not named can still send what a form can
send, and only the response is kept from it. The log has a line for each such response.
A form can send the text of a JSON value too, with the type `text/plain`. So a handler that
takes JSON is safe from the pages of others when it looks at the `Content-Type`.
`Kirin.validated`, GraphQL and tRPC do so, `Kirin.json_body` does not.

To let other pages read but change nothing, put `cors` around the `GET` routes only.

### Security Headers

```ocaml
let one_year = 365. *. 24. *. 3600.

let () = Kirin.start
  @@ Kirin.security_headers ~https_for:one_year
  @@ Kirin.router routes
```

All responses get these fields, also errors. A field that a handler has set stays. When it
has set `X-Frame-Options`, there is no `frame-ancestors`, because browsers would ignore the
other field then.

| Field | What a browser does |
|---|---|
| `X-Content-Type-Options: nosniff` | Takes the `Content-Type` as it is, and does not run an uploaded text as a script |
| `Content-Security-Policy: frame-ancestors 'self'` | Does not show the page in a frame of another site, where somebody could lay it under a button of theirs. `~frames` names others that may, or `` `Nobody`` |
| `Content-Security-Policy` with the text of `~csp` | What the policy says |
| `Strict-Transport-Security` with `~https_for` | Uses only HTTPS for this host, for so many seconds. There is no way back before they are over, so begin with an hour |

A policy can allow the scripts inside of a page by their hash. Such a page is the same for
everybody, and a cache can keep it:

```ocaml
let csp = "script-src 'self' " ^ Kirin.Security_headers.script_hash theme_js
let page = "<script>" ^ theme_js ^ "</script>" ^ content
```

### Custom Middleware

```ocaml
let my_middleware : Kirin.middleware = fun handler req ->
  (* Before handler *)
  let resp = handler req in
  (* After handler *)
  resp
```

What comes after the handler is skipped when it raises, and also when it is cancelled
because its client has left. So a middleware gives back with `Fun.protect` what it has
taken:

```ocaml
let at_most n : Kirin.middleware = fun handler ->
  let free = Atomic.make n in
  fun req ->
    Fun.protect
      ~finally:(fun () -> Atomic.incr free)
      (fun () ->
        if Atomic.fetch_and_add free (-1) > 0 then handler req
        else Kirin.problem `Service_unavailable)
```

What belongs to every response is for `on_response`. It gets the response to a
failure as well, and then the exception goes on:

```ocaml
let with_version : Kirin.middleware =
  Kirin.on_response (fun _req response ->
    Kirin.set_header "X-Version" version response)
```

**Example - Authentication:**
```ocaml
let auth_required : Kirin.middleware = fun handler req ->
  match Kirin.header "Authorization" req with
  | Some token when verify_token token -> handler req
  | _ -> Kirin.problem `Unauthorized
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
  ?hidden:string list -> ?codings:Compress.coding list -> ?memory:int ->
  at:string -> string -> Static.t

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
| `~codings` | The forms of a text (default: gzip), see [Other Codings](#other-codings). Each of them is made when the program starts, one text after the other. |
| `~memory` | How many bytes stay in memory (default: 64 MiB): all texts in the first coding first, then in the next one, then the texts as they are, then the other files, and of each the small ones first. What does not fit is read from the disk while it is sent, and a compressed form that does not fit is not there. The log says so. |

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

Do not copy a release over the files of a program that still runs. What it reads from the disk
has other content then than its URL promises, so those requests fail, and a response that has
begun is cut. Content of the same size and with the same time is not even noticed.

### Files for Some Users

<!-- with open Kirin_auth -->
```ocaml
let papers = Kirin.Static.load_exn ~for_one_user:true ~at:"/members" "members"

(* [member] is a check, as in the chapter on access. *)
let only_members handler = Auth.require member (fun _member -> handler)

let members =
  Kirin.scope "/members" [ only_members ]
    [ Kirin.get "/*" (Kirin.Static.middleware papers (fun _ -> Kirin.not_found ())) ]
```

`~for_one_user:true` makes every policy private, so that only browsers keep the files.
Without it a CDN keeps a file for a year after the first member has asked for it, and
gives it to everybody who has the URL. [`Auth.require`](#access) prevents that: it sends
`private, no-store` in place of `public`. But then browsers do not keep the file either,
and load it again for each page.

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

The page has its tag, its compressed forms and its policy. `page` raises
`Invalid_argument` when there is no such file.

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
upload. When that disk [hangs](#a-disk-that-hangs), pages without files go on. `url` returns
the name without a hash, so the same pages work with both.

A program that changes such a file should put a new one into its place, as `Fs_compat.save` and
`mv` do. When it writes into the old one, a client that is just getting it can have a part of
both.

A page or an SVG that a user uploads can run scripts, and they may do what every page
of its host may do. So show uploads on a host of their own, or as downloads:

```ocaml
let uploads = Kirin.Static.live ~at:"/uploads" "/var/lib/app/uploads"

let download req =
  Kirin.Static.middleware uploads (fun _ -> Kirin.not_found ()) req
  |> Kirin.attachment "upload"
```

Pages with htmx need `Hx.only_html` around the router as well. htmx does not know what a
download is, and would put it into the page.

### One File

```ocaml
Kirin.get "/robots.txt" (Kirin.file "public/robots.txt")

Kirin.get "/report" (fun req ->
  Kirin.file "/srv/report.pdf" req |> Kirin.attachment "보고서.pdf")
```

The path is up to the program. For names from a client there is `Static.live`.

### Media Types

One table says what the ending of a name means, and which files are worth compressing:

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
```

```ocaml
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
- The same key can sign [values for links](#signed-values). Neither is accepted in the
  place of the other.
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
  works until it expires. To end a login everywhere, keep it on the server, in a
  [session](#sessions).

---

## Signed Values

`Kirin.Signed` signs a value that a client gets and brings back, such as the token in a
link of a mail:

```ocaml
let key = Kirin.Signed.key (Sys.getenv "SIGNING_KEY")
let unsubscribe = Kirin.Signed.make ~key ~valid_for:(30 * 24 * 3600) "unsubscribe"

let link user_id =
  "https://example.com/unsubscribe?token=" ^ Kirin.Signed.sign unsubscribe user_id

let unsubscribe_page req =
  match Option.map (Kirin.Signed.verify unsubscribe) (Kirin.query "token" req) with
  | Some (Ok user_id) -> ask_whether_to_unsubscribe user_id
  | Some (Error `Expired) -> Kirin.html "This link is too old."
  | Some (Error `Invalid) | None -> Kirin.not_found ()
```

- The server stores nothing. A text is signed for one purpose and for some time. For
  any other purpose it is `` `Invalid ``.
- The text has letters, digits, `-`, `_` and `.`, so it stands in a URL as it is.
- It is not encrypted.
- It works as often as it is used. For something that may happen only once, sign a value
  that changes when it happens: for a new password, the user together with the time of
  the last change.
- One key is enough for links and [signed cookies](#signed-cookies). Neither is accepted
  in the place of the other.

---

## Requests from Other Sites

A browser adds the cookies of a site to every request for it, whichever page made the
browser send it. So a form on any page could act in the name of somebody who is logged
in here. One function around the application refuses such requests:

```ocaml
let app = Kirin.Cross_origin.protect (Kirin.router routes)
```

Forms need no token for it, and handlers need nothing at all.

A request with any method but GET, HEAD and OPTIONS gets a 403 when the browser says in
`Sec-Fetch-Site` that a page of another origin made it. For browsers from before 2023,
which do not say that, `Origin` is compared with `Host`. A request with neither field
comes from a program, and passes.

- A handler for GET must not change anything.
- A subdomain is another origin. `~trusted:[ "https://admin.example.com" ]` lets in the
  pages of the origins that it names.
- A script of such a page also needs [CORS](#cors) to read the answers.
- Behind a proxy that changes `Host`, tell [`behind_proxies ~host`](#behind-a-proxy) in
  which field the proxy writes the host, or put the origin of the site into `~trusted`.
- An API for pages from everywhere, which knows its callers by a token and not by a
  cookie, needs no protection.

The documentation of `Cross_origin` says which clients are not protected.

---

## Sessions

`Kirin_auth.Session` (library `kirin.auth`) is what the server knows about a visitor from
one request to the next. The browser gets a cookie with a random id. The data stay on the
server, as a value of a type of your own:

<!-- with
type user = { id : int }
-->
```ocaml
open Kirin_auth

type login = { user_id : int }

let store = Session_store.memory ()
let to_json { user_id } = `Assoc [ ("user_id", `Int user_id) ]

let schema =
  Kirin.Schema.(
    obj
      (let+ user_id = field "user_id" (int ()) in
       { user_id }))

let sessions =
  Session.create ~store ~idle:(30 * 60) ~lifetime:(12 * 60 * 60) ~to_json schema "login"

let log_in (name, password) req =
  match check_password name password with
  | Some user ->
    Kirin.redirect_local ~default:"/account" (Kirin.query "next" req)
    |> Session.start sessions req { user_id = user.id }
  | None -> login_page "Wrong name or password."

let log_out req = Session.stop sessions req (Kirin.redirect "/")
```

| Function | What it does |
|---|---|
| `Session.start sessions req data resp` | begins a session, and puts its cookie on `resp` |
| `Session.check sessions` | finds the data, see [Access](#access) |
| `Session.update sessions req change respond` | stores the data that `change` makes, and answers with `respond` |
| `Session.stop sessions req resp` | ends the session, and removes the cookie |

- `"login"` is what these sessions are for. Every kind of session needs a text of its own,
  which no other kind in the same store has. The id of one is worth nothing for another.
- A visitor for whom nothing is stored has no session and gets no cookie.
- The server ends a session `idle` seconds after its last request, and `lifetime` seconds
  after its start.
- Every `start` makes a new id, and the session of before ends. The store has only a hash
  of the id.
- When several requests change one session at the same time, `update` loses no change. It
  may call `change` more than once, so `change` should do nothing but compute.
- The cookie is `Kirin.Cookie.make "__Host-session"`, which needs HTTPS. For development
  without it, pass `~cookie:(Kirin.Cookie.make ~secure:false "session")`.
- When a release changes the type, the data of a running session may not fit any more.
  Then there is no session, and Kirin logs a warning. A new field with a default in the
  schema does not end any session.
- When the store cannot answer, the client gets a 503.

### A Message for the Next Page

`change` returns the new data, and a result for `respond`. So it can take something out,
and only one request gets it. Here a form leaves a message, and the next page shows it once.
Both handlers are behind `Auth.require`, which gives them the user:

<!-- with open Kirin_auth -->
```ocaml
let messages =
  Session.create ~store ~idle:(30 * 60) ~lifetime:(12 * 60 * 60)
    ~cookie:(Kirin.Cookie.make "__Host-messages")
    ~to_json:(fun texts -> `List (List.map (fun text -> `String text) texts))
    Kirin.Schema.(list (string ()))
    "messages"

let save_settings _user req =
  Session.update messages req ~initial:[]
    (fun texts -> ("Saved" :: texts, ()))
    (fun _ -> Kirin.redirect "/settings")

let settings _user req =
  Session.update messages req
    (fun texts -> ([], texts))
    (fun texts -> settings_page (Option.value texts ~default:[]))
```

### Remember Me

Somebody who ticks a box at the login stays logged in when the browser is closed. That is a
second kind of session, with longer times and a cookie that has a `max_age`:

<!-- with
open Kirin_auth
type login = { user_id : int }
type user = { id : int }
-->
```ocaml
let day = 24 * 60 * 60

let remembered =
  Session.create ~store ~idle:(30 * day) ~lifetime:(90 * day)
    ~cookie:(Kirin.Cookie.make ~max_age:(90 * day) "__Host-remembered")
    ~to_json schema "remembered login"

let login = Auth.first [ Session.check sessions; Session.check remembered ]

(* The other one ends, or the browser would have two logins, maybe of two people. *)
let log_in user ~remember req =
  let wanted, other = if remember then (remembered, sessions) else (sessions, remembered) in
  Kirin.redirect "/account"
  |> Session.stop other req
  |> Session.start wanted req { user_id = user.id }

let log_out req =
  Kirin.redirect "/"
  |> Session.stop sessions req
  |> Session.stop remembered req
```

`login` is a [check](#access), like `Session.check sessions`.

### Stores

`Session_store.memory` keeps the sessions in the process. They end with it, and other
processes do not know them. `Kirin_db.Session_store` keeps them in PostgreSQL or SQLite.
All programs with this database share its table, so also between them no two kinds of
sessions may have the same purpose. The table is one of the [migrations](#migrations) of the
application:

<!-- with open Kirin_auth -->
```ocaml
let migrations = [ Kirin_db.Session_store.migration ~version:1 ]

(* [db] comes from [Kirin_db.connect], [migrate] is the function below "Migrations",
   and [app] makes the routes. *)
let serve ~sw ~env db =
  migrate db;
  let sessions =
    Session.create
      ~store:(Kirin_db.Session_store.create db)
      ~idle:(30 * 60) ~lifetime:(12 * 60 * 60) ~to_json schema "login"
  in
  Kirin.run ~sw ~env (app sessions)
```

For another place, make a `Session_store.t`. It is a record of four functions.

---

## Access

A check finds out who sends a request. `Auth.require` puts it in front of a handler, which
gets the answer as its first argument. So the handler cannot run without the check:

<!-- with
open Kirin_auth
type login = { user_id : int }
-->
```ocaml
type role = Member | Admin
type user = { id : int; name : string; role : role }

(* The session has the id, and [find_user] looks into the database. *)
let known user_id = Option.to_result (find_user user_id) ~none:Auth.Unknown
let user = Session.check sessions |> Auth.and_then (fun { user_id } -> known user_id)
let admin = Auth.only (fun user -> user.role = Admin) user

let account user _req = Kirin.text ("Hello " ^ user.name)

let routes =
  [ Kirin.get "/" (Auth.optional user home);
    Kirin.get "/account" (Auth.require ~login:"/login" user account);
    Kirin.post "/articles" (Auth.require admin add_article) ]
```

| Check | Who it finds |
|---|---|
| `Session.check sessions` | the data of the session |
| `Auth.bearer verify` | what `verify` makes of the token in `Authorization: Bearer` |
| `Auth.api_key verify` | what `verify` makes of the key in `X-API-Key`, or in another header |
| `Auth.and_then f check` | what `f` makes of the one that `check` finds |
| `Auth.only may check` | the same as `check`, and a 403 for those who may not |
| `Auth.first checks` | the first one that a check finds: a page and a program can use one route |

- Somebody who is not known gets a 401 with `WWW-Authenticate`. With `~login`, a browser
  that opens a page is sent to the login page instead. The page that it wanted is in the
  query as `next`, and `Kirin.redirect_local` leads back to it.
- The 401 and the 403 are [errors](#error-responses) like all others, so `on_problem`
  decides how they look.
- The response gets `Cache-Control: private, no-store`, unless the handler has set one
  with `private`, `no-store` or `no-cache`. So no shared cache keeps the page of one user.
- `Auth.run check req` is what the check says, as a `result`. It is for code that writes
  its own answers, such as a function that tells an MCP server who is calling.
- `Auth.input check` is for a route of [`Kirin.Api`](#openapi). The handler gets the
  principal together with what the route reads, and the document says what a client has to
  send. For a check from `Auth.make`, `~credentials` says it.

To make sure that every route names its rule, make the routes with functions that ask for
it. A route without a rule then does not compile:

<!-- with open Kirin_auth -->
```ocaml
let get path rule handler = Kirin.get path (rule handler)
let post path rule handler = Kirin.post path (rule handler)

let routes =
  [ get "/" (Auth.optional user) home;
    get "/login" Auth.everyone login_form;
    get "/account" (Auth.require ~login:"/login" user) account;
    post "/articles" (Auth.require admin) add_article ]
```

When handlers do not need to know who it is, a check is a middleware for a whole scope:

<!-- with open Kirin_auth -->
```ocaml
let admins_only handler = Auth.require admin (fun _admin -> handler)

let admin_routes =
  Kirin.scope "/admin" [ admins_only ]
    [ Kirin.get "/dashboard" dashboard; Kirin.get "/users" users ]
```

---

## Passwords

`Kirin_auth.Password` (library `kirin.auth`) stores passwords as
PBKDF2-HMAC-SHA256 hashes (RFC 8018).

<!-- interface of Kirin_auth.Password -->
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
when the app starts:

```ocaml
let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let pool =
    Eio.Executor_pool.create ~sw ~domain_count:2 (Eio.Stdenv.domain_mgr env)
  in
  Kirin.run ~sw ~env (routes ~pool)
```

A job on the pool must not call `hash` or `verify` with the same pool. It would
wait for a free worker while it keeps one busy.

`needs_rehash` is `true` for a hash that Kirin stored before 3.0 and for one with
fewer iterations than the default. A login is the only time when the password is
known, so replace such a hash there:

<!-- with
open Kirin_auth
type user = { password_hash : string }
-->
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

## JSON Web Tokens

`Jwt`, in the package `kirin-oauth`, is for claims that one program signs and another one
checks, such as the token of an API:

<!-- with
type user = { id : int }
-->
```ocaml
open Kirin_auth
open Kirin_oauth

let key = Jwt.hs256 (Sys.getenv "JWT_KEY")
let issuer = "https://example.com"
let audience = "https://example.com/api"

let token_for user =
  Jwt.sign key ~issuer ~audience ~valid_for:3600 [ ("user_id", `Int user.id) ]

let by_token =
  Auth.bearer (fun token ->
    match
      Jwt.verify [ key ] ~issuer ~audience Kirin.Schema.(obj (field "user_id" (int ()))) token
    with
    | Ok user_id -> known user_id
    | Error error ->
      Kirin.Logger.info "A token was refused: %s" (Jwt.error_message error);
      Error Auth.Unknown)
```

- `verify` accepts a token that one of the keys has signed, from this issuer, for this
  audience, and before its end. The schema reads the claims.
- A key belongs to one algorithm, so the header of a token cannot choose another one.
  `hs256` needs 32 random bytes, `hs384` 48, and `hs512` 64.
- `Jwt.jwks text` reads the keys that a login server publishes, for RS256 and ES256. It
  replaces them from time to time, so load them again, for example every hour.
- The error is a closed variant. `Jwt.error_message` makes a line for the log, the only place
  that says why a token was refused: the client gets a 401 without a reason.
- A token is good until its end, whatever happens to its user. For pages in a browser use
  a [session](#sessions), and for a link a [signed value](#signed-values).

---

## Login with Another Site

`Oauth2`, in the package `kirin-oauth`, logs people in with an account at Google, Microsoft,
GitHub, Discord, or any provider of OpenID Connect or OAuth 2.0. It takes two routes:

<!-- with
type login = { user_id : int }
-->
```ocaml
open Kirin_auth
open Kirin_oauth

let google =
  Oauth2.google
    { id = Sys.getenv "GOOGLE_ID";
      secret = Sys.getenv "GOOGLE_SECRET";
      redirect_uri = "https://app.example.com/login/google/done" }

let log_in req = Oauth2.start ?return_to:(Kirin.query "next" req) google

let logged_in ~http req =
  Oauth2.finish ~http google req (function
    | Ok { identity; return_to; tokens = _ } ->
      Kirin.redirect (Option.value return_to ~default:"/")
      |> Session.start sessions req { user_id = find_or_add_user identity }
    | Error (Denied | Not_started) -> Kirin.redirect "/login"
    | Error error ->
      Kirin.Logger.error "Login with Google: %s" (Oauth2.error_message error);
      Kirin.problem `Bad_gateway ~detail:"Google does not answer. Please try again later.")

let routes ~http =
  [ Kirin.get "/login/google" log_in;
    Kirin.get "/login/google/done" (logged_in ~http) ]
```

`http` is a function that sends a request. With the [HTTP client](#http-client) of Kirin it
is `http client`:

<!-- with
open Kirin_oauth
module Client = Kirin_client
-->
```ocaml
let http client { Oauth2.meth; url; headers; body } =
  let body =
    match meth with
    | `GET -> None
    | `POST -> Some { Client.content_type = "application/x-www-form-urlencoded"; bytes = body }
  in
  match Client.request client (meth :> Http.Method.t) url ~headers ?body with
  | Ok { status; body; _ } -> Ok (Http.Status.to_int status, body)
  | Error error -> Error (Client.Error.to_string error)
```

Another client will do as well, if it checks the certificate of the server and has a limit
for the time and the size of an answer.

- `identity.issuer` and `identity.subject` name the account. Store both with your user, and
  find the user by them.
- `identity.email` is an address and whether the provider has verified it. If it has not,
  anybody can have entered it. Microsoft does not say so, so there it never is.
- `finish` checks `state`, PKCE, and the issuer, the audience, the times and the nonce of the
  `id_token`. A callback counts once, and only in the browser that has started the login.
- `Oauth2.openid` is for another provider of OpenID Connect, and `Oauth2.custom` for one with
  OAuth 2.0 alone. Kakao, for example, needs `~scopes`, because it refuses a login that asks
  for something that is not set up there. The documentation of `openid` has the declaration.
- A login with Apple that asks for a name or an address does not work. Apple then sends the
  browser back with a form, and the cookie of the login does not come with that.
- A GitHub App needs the permission "Email addresses" to read the address of a user.
- `Oauth2.refresh` gets new tokens without the browser.

---

## HTML

### Elements and Attributes

<!-- interface of Html -->
```ocaml
(* In Kirin.Html *)
type t
type attribute

(** Text is shown as it is, whatever is in it *)
val text : string -> t
val textf : ('a, unit, string, t) format4 -> 'a

(** HTML that another program has made *)
val raw : string -> t
val empty : t
val concat : t list -> t

(** One function for each element of the HTML standard, for example *)
val div : attribute list -> t list -> t
val br : attribute list -> t
val textarea : attribute list -> string -> t

(** Custom elements, SVG and MathML *)
val element : string -> attribute list -> t list -> t

(** One for each attribute, for example *)
val a_class : string -> attribute
val a_disabled : attribute
val a_tabindex : int -> attribute

(** Others, and data-* and aria-* *)
val attribute : string -> string -> attribute
val a_data : string -> string -> attribute
val a_aria : string -> string -> attribute

val a_when : bool -> attribute -> attribute
```

**Example:**
```ocaml
open Kirin.Html

let field ~name ~value error =
  label []
    [ text name;
      input [ a_name name; a_value value; a_when (error <> None) (a_aria "invalid" "true") ];
      (match error with None -> empty | Some error -> strong [ a_role "alert" ] [ text error ]) ]
```

`text` and the values of attributes are escaped when the page is written. A string cannot be
used where HTML is wanted, so the compiler finds each place where that would be forgotten.
`raw` is the exception. It is for the output of a program that you trust: a template, or a
Markdown library that removes scripts.

- `title` and `textarea` contain nothing but text, so they take a string. Elements without
  content, such as `br` and `input`, take attributes only.
- When an element has two attributes with one name, the last one counts. Classes add up:
  `[ a_class "seat"; a_when taken (a_class "taken") ]`.
- Names that HTML cannot have raise `Invalid_argument`. So does `attribute "onclick"`:
  `a_on "click" program` says that its text is a program.
- Which element may be inside of which is not checked.

### Addresses

<!-- interface of Url -->
```ocaml
(* In Kirin.Url *)
val path : ?query:(string * string) list -> ?fragment:string -> string list -> string
val ascii : string -> string
val block_script : string -> string
```

**Example:**
```ocaml
Kirin.Url.path [ "seats"; "A/1" ] ~query:[ ("day", "1 May") ]
(* /seats/A%2F1?day=1+May *)
```

`path` makes an address of this site from parts that may contain anything: they cannot lead to
another place or to another site. A browser changes the parts `.` and `..`, also when they are
escaped, and an empty first part would be the start of a host. These lead to a page that does
not exist.

`ascii` writes a whole address as a header field needs it: `/경기?q=a b` is
`/%EA%B2%BD%EA%B8%B0?q=a%20b` there. `Kirin.redirect` does that itself.

A browser runs an address that begins with `javascript:`. In `a_href`, `a_src`, `a_action` and
`a_formaction`, such an address becomes `about:blank#blocked`. Other places need
`block_script`.

### Scripts and Styles

<!-- interface of Html -->
```ocaml
val script : attribute list -> t
val inline_script : attribute list -> string -> t
val json_script : attribute list -> Yojson.Safe.t -> t
val style : attribute list -> string -> t
```

What is inside of a script is not HTML, and nothing in it can be escaped. So a script gets
its values from an attribute, or from an element of their own:

<!-- with open Kirin.Html -->
```ocaml
json_script [ a_id "seats" ] (`List (List.map seat_to_json seats))
```

```javascript
const seats = JSON.parse(document.getElementById("seats").textContent)
```

`Kirin.Json.for_script` is the text inside of that element, for HTML that is made in another
way. `inline_script` and `style` raise `Invalid_argument` for a text that a browser would not
read to its end.

### htmx

The library `kirin.htmx` is for htmx 2. Its attributes are those of `Kirin.Html`:

<!-- with type seat = { id : string; name : string } -->
```ocaml
open Kirin.Html
module Hx = Kirin_htmx

let row seat =
  li []
    [ text seat.name;
      button
        [ Hx.delete (Kirin.Url.path [ "seats"; seat.id ]); Hx.target "closest li"; Hx.swap `Delete;
          Hx.confirm (Printf.sprintf "Delete %s?" seat.name) ]
        [ text "Delete" ] ]
```

<!-- interface of Kirin_htmx -->
```ocaml
(** The part for htmx, and the whole page for everybody else *)
val respond :
  ?status:Http.Status.t -> layout:(Kirin.Html.t -> Kirin.Html.t) -> Kirin.Html.t ->
  Kirin.Request.t -> Kirin.Response.t

(** Leaves the page, with htmx and without it *)
val redirect : string -> Kirin.Request.t -> Kirin.Response.t

(** Around the router: htmx gets HTML, and nothing else *)
val only_html : Kirin.handler -> Kirin.handler

(** For the head of the page *)
val config : ?settings:(string * Yojson.Safe.t) list -> unit -> Kirin.Html.t
```

**Example:**
<!-- with
open Kirin.Html
module Hx = Kirin_htmx
-->
```ocaml
let page part =
  html [ a_lang "en" ]
    [ head [] [ title [] "Seats"; Hx.config (); script [ a_src "/htmx.min.js"; a_defer ] ];
      body [] [ part ] ]

let show_seats req = Hx.respond ~layout:page (seat_list (load_seats ())) req

let add_seat req =
  match Kirin.Input.form seat req with
  | Ok seat -> save seat; Kirin.redirect "/seats"
  | Error error -> Hx.respond ~status:`Unprocessable_entity ~layout:page (seat_form error) req
```

A form needs `a_method` and `a_action`, too. Until htmx has loaded, the browser sends the form
itself. Without the two it puts all fields, a password as well, into the address of the page:

<!-- with
open Kirin.Html
module Hx = Kirin_htmx
-->
```ocaml
let log_in =
  form [ a_method `POST; a_action "/login"; Hx.post "/login" ]
    [ input [ a_type "password"; a_name "password" ]; button [] [ text "Log in" ] ]
```

[`examples/shopping_list`](../examples/shopping_list/shopping_list.ml) is a list with such
forms. It works without JavaScript, too.

By itself, htmx 2 shows no answer with a status from 400 on. `config` makes it show those with
422, so a form comes back with its mistakes. It also changes two other rules: an element with
`Hx.swap_oob` has to be at the top of an answer, and when somebody goes back to a page that
htmx has not kept, the browser loads it again.

After a usual redirect, the browser gets the next page without a word to htmx, which puts it
where the answer would have been. That is right for the list after `add_seat`. To leave the
page, for example to log in, there is `Hx.redirect`.

**What is no HTML.** htmx reads every answer as HTML, whatever its `Content-Type` is, and runs
the scripts in it. With `Hx.boost`, a click on a link to a download puts the file into the page,
and perhaps a stranger has uploaded it. So `Hx.only_html` belongs around the router:

<!-- with module Hx = Kirin_htmx -->
```ocaml
let () = Kirin.start @@ Kirin.compress @@ Hx.only_html @@ Kirin.router routes
```

Then a download is for the browser, and so is a text or a picture that a boosted link leads to,
or a redirect to another site. The handler runs once more for these. Every other text arrives as
HTML that shows it. In a handler for htmx, write `Kirin.fragment (text message)` in place of
`Kirin.text message`.

**HTML from others.** A program that cleans it has to remove the attributes and elements that
begin with `hx-` and `data-hx-`, and `template`. An element with `hx-disable` around it is not
enough: htmx looks for some of them in the whole answer before it looks at that.

**Caches.** Most caches between the server and the browser, such as a CDN, know a response by
its address only. They would show the part to people who want the page, so `respond` and
`redirect` keep them out (`Cache-Control: private, no-cache`). A page that they may keep needs
an address that always gives the page, and other addresses for its parts, with
`Kirin.fragment`.

`Hx.Request` has what a request says: `is_htmx`, `target`, `trigger`, `prompt` and others.
`Hx.Response` has what a response can tell htmx:

<!-- with module Hx = Kirin_htmx -->
```ocaml
Kirin.fragment (row seat)
|> Hx.Response.trigger "seats-changed" ~detail:[ ("free", `Int free) ]
|> Hx.Response.push_url (`Address "/seats")
```

## Templates

A template is a text with gaps in it. It is parsed once, when the program starts, and
rendered for every request.

### Parsing

<!-- interface of Template -->
```ocaml
(* In Kirin.Template, like everything in this chapter *)

(** The template, or the first mistake in the text *)
val parse : string -> (t, error) result

(** The same for a template in the program text. Raises [Invalid_argument] *)
val parse_exn : string -> t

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
  match Kirin.Template.parse "{{#if admin}}<a href=/admin>Admin</a>" with
  | Ok _ -> ()
  | Error e -> prerr_endline (Kirin.Template.error_to_string e)
  (* line 1, column 1: {{#if admin}} has no {{/if admin}} *)
```

### Context

<!-- interface of Template -->
```ocaml
(** The values of a page *)
type context = Yojson.Safe.t

val empty_context : context

(** An object of strings *)
val context : (string * string) list -> context

(** An object of any values *)
val context_of : (string * Yojson.Safe.t) list -> context
```

### Rendering

<!-- interface of Template -->
```ocaml
(** The template for {{> name}}. None prints nothing *)
type partials = string -> t option

(** The text of the page *)
val render : ?partials:partials -> context -> t -> string

(** The page as a response *)
val html : ?partials:partials -> context -> t -> Response.t

(** Replaces {{name}} in plain text, without escaping *)
val interpolate : string -> (string * string) list -> string

(** For HTML text, and for attribute values in quotes *)
val html_escape : string -> string
```

`interpolate` reads the text once and never looks into the values. A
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
- Every other text between two braces is a mistake that `parse`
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
let page = Kirin.Template.parse_exn {|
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
  Kirin.Template.html
    (Kirin.Template.context_of [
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

<!-- interface of I18n -->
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

<!-- interface of I18n -->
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
a page, print a translation with `Kirin.Html.text`, or with `{{name}}` in a template.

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
  |> Kirin.add_header "vary" "Accept-Language"
```

### Plural Forms

<!-- interface of I18n -->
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

<!-- with module I18n = Kirin.I18n -->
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

<!-- interface of I18n -->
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
<!-- with module I18n = Kirin.I18n -->
```ocaml
let texts () =
  match I18n.load_directory ~path:"locales" (I18n.create ()) with
  | Ok catalogue -> catalogue
  | Error error -> failwith (I18n.load_error_to_string error)
  (* locales/ko.json: "items" has plural forms, but not "other" *)
```

### The Locale of a Request

<!-- interface of I18n -->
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

<!-- with module I18n = Kirin.I18n -->
```ocaml
let page req =
  let header = Option.value (Kirin.header "accept-language" req) ~default:"" in
  let locale = I18n.detect_locale catalogue header in
  let t = I18n.translator catalogue ~locale in
  let greeting = t "greeting" ~args:[ ("name", "Mina") ] () in
  Kirin.page Kirin.Html.(html [ a_lang locale ] [ body [] [ p [] [ text greeting ] ] ])
  |> Kirin.add_header "vary" "Accept-Language"
```

A page with a tag of its own has the locale in the tag, and `Vary` in `~headers`: see
[Conditional Requests](#conditional-requests).

### Numbers, Money and Dates

<!-- interface of I18n -->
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

<!-- interface of Websocket -->
```ocaml
type t
type message = Text of string | Binary of string

(** Which web pages may connect. [`Same_host] are those of [Request.host]. *)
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

<!-- interface of Websocket -->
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
| Open connections | count in `max_connections` and in `max_requests` |

---

## Hub

`Kirin.Hub` passes messages on to everybody who follows. The interface file has
the details.

<!-- interface of Hub -->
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

<!-- interface of Sse -->
```ocaml
val data : string -> event                (* arrives as a "message" event *)
val event : string -> string -> event     (* the name, the data *)
val with_id : string -> event -> event
val with_retry : int -> event -> event    (* milliseconds *)
val encode : event -> string
```

### Responses

<!-- interface of Sse -->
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

Every open stream counts in `max_connections` and in `max_requests`.

---

## HTTP Client

`Kirin_client`, in the package `kirin-client`: HTTP/1.1, and TLS for `https`. It does
not need the rest of Kirin, so a program that only asks other servers links no
framework.

```ocaml
module Client = Kirin_client

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let client = Client.create ~sw ~env () in
  Kirin.run ~sw ~env (routes client)
```

A program needs one client. Many fibers may use it at the same time, in every
domain. It keeps up to 8 idle connections for each server and 64 in all, for 30
seconds. It does not limit how many are in use: a program that asks one server a
thousand things at once opens a thousand connections. For these it looks up the name of
the server once. Each look-up takes a thread, so at most 64 names are looked up at the
same time, and the next one waits in line.

### Requests

<!-- interface of Kirin_client -->
```ocaml
val request :
  ?limits:Limits.t ->
  ?redirects:int ->                       (* follow so many; default: 0 *)
  ?retries:int ->                         (* so many more tries; default: 0 *)
  ?query:(string * string) list ->
  ?headers:(string * string) list ->
  ?body:content ->
  t -> Http.Method.t -> string -> (string response, Error.t) result

(* [get client url] and [post client url ~body] are short for two of them. *)

val json : Yojson.Safe.t -> content
val form : (string * string) list -> content
```

A status such as 404 or 500 is a response, and no error:

<!-- with module Client = Kirin_client -->
```ocaml
let last_release client req =
  let part name = Client.Url.encode (Kirin.param name req) in
  let url =
    Printf.sprintf "https://api.github.com/repos/%s/%s/releases/latest" (part "owner")
      (part "project")
  in
  match Client.get client url ~retries:2 with
  | Ok { status = `OK; body; _ } -> Kirin.json_string body
  | Ok { status = `Not_found; _ } -> Kirin.not_found ()
  | Ok _ -> Kirin.problem `Bad_gateway
  | Error error ->
    Kirin.Logger.warn "%s" (Client.Error.to_string error);
    Kirin.problem `Bad_gateway
```

[`examples/http_client`](../examples/http_client/app.ml) reads such an answer with a
`Schema`.

An identifier from outside goes through `Url.encode`, and values for the query go into
`~query`. A URL that two programs may read in two ways is refused: `..` in the path, a
user name in front of the host, a host such as `127.1`.

### Errors

An error has a `reason`, and says whether a server may have got the request (`sent`).
When it says `false`, the request can be made again, whatever it asks for.

| `reason` | |
|---|---|
| `Bad_url _`, `Bad_method`, `Bad_header _` | The program made a mistake, or let somebody else make one. |
| `Unknown_host`, `Cannot_connect _`, `Timed_out Connect` | There is no server, or not now. |
| `Forbidden_address` | `allow` did not take the address, see below. |
| `Untrusted _`, `No_tls _`, `No_authorities _` | It is not the server that was meant, or nobody can tell. |
| `Timed_out Silence`, `Timed_out Whole`, `Connection_lost` | There was no response, or not all of it. |
| `Bad_response _`, `Too_large _` | There was one, and it cannot be used. |
| `Client_closed` | The switch of the client has ended. |

### Limits

| `Limits.default` | | until |
|---|---|---|
| `connect` | 10 s | there is a connection, with the name looked up and TLS agreed on |
| `silence` | 60 s | the next bytes of a body arrive, or the server has taken the next 64 KiB of the request |
| `whole` | 20 s | the last byte of the response, with redirects, further tries, and pauses |
| `body_size` | 10 MiB | (the body in memory) |

`whole` is shorter than the 30 seconds that a handler has, so a handler can still say
what went wrong. For an API that thinks for a minute it has to be longer, and the limit
of the handler as well:

<!-- with module Client = Kirin_client -->
```ocaml
let patient = { Client.Limits.default with whole = 120. }
let client = Client.create ~sw ~env ~limits:patient ()
```

### The same request twice

Without being asked the client sends a request again in one case. A server closes an
idle connection when it likes, also while the next request is on its way. When a
connection that had been idle ends without a byte of a response, the request goes over
a new one if nothing of it had left, or if its method says that twice is the same as
once: GET, HEAD, OPTIONS, TRACE, PUT and DELETE.

`~retries:2` allows two more tries, whatever the method. The request may arrive more
than once then: a service that takes payments wants an identifier for that, often in the
field `Idempotency-Key`. Another try follows the statuses 429, 502, 503 and 504, and an
error before the head of a response was complete. The pauses are half a second at first,
then twice as long each time, less a part by chance, which `create ~random` can choose.
`Retry-After` makes them longer. A pause that does not fit into `whole` is not made.

### Redirects

A redirect is a response like any other. An API that sends one was often not meant, and
the request may have gone out without TLS already. `~redirects:5` follows up to five:

- After 303, and for a POST also after 301 and 302, the next request is a GET.
- To another scheme, host or port only a GET or HEAD without a body goes on, with no
  header fields but `Accept`, `Accept-Encoding`, `Accept-Language` and `User-Agent`. The
  others may be a secret for the first server.
- It never leads from `https` to `http`.

### Cookies

A client keeps no cookies. `with_cookies` makes another one that does, for one user of
other servers:

<!-- with module Client = Kirin_client -->
```ocaml
let messages client ~name ~password =
  let user = Client.with_cookies client in
  let fields = Client.form [ "name", name; "password", password ] in
  match Client.post user "https://forum.example.com/login" ~body:fields with
  | Ok _ -> Client.get user "https://forum.example.com/messages"
  | Error error -> Error error
```

It keeps the rules of browsers about domains, paths, `Secure`, `SameSite` and expiry, in
memory only. A request is like one for an address that somebody has typed, so all cookies go
along. It is one of another site when a redirect between two sites has led to it: then a
cookie with `SameSite=Strict` stays here, and one with `Lax` or without the attribute goes
along only when the method reads, such as GET.

There is no list of domains such as `co.uk` in it, under which anybody can have a name.
`a.co.uk` and `b.co.uk` are one site here, and one can set a cookie for the other. So give
servers that do not trust each other two clients.

### Bodies as They Come

<!-- interface of Kirin_client -->
```ocaml
val with_response :
  ?limits:Limits.t -> ?redirects:int -> ?retries:int -> ?query:(string * string) list ->
  ?headers:(string * string) list -> ?body:content ->
  t -> Http.Method.t -> string -> (Body.t response -> 'a) -> ('a, Error.t) result
```

The function gets the response when its head is there, and reads the body as far as it
wants to. `whole` ends then, and only `silence` counts.

<!-- with module Client = Kirin_client -->
```ocaml
let save client url path =
  Client.with_response client `GET url (fun response ->
    match response.status with
    | `OK ->
      Eio.Path.with_open_out ~create:(`Or_truncate 0o600) path (fun file ->
        Eio.Flow.copy (Client.Body.source response.body) file);
      Ok ()
    | status -> Error status)
```

`Client.Events` reads an event stream, which is how the APIs of language models answer:

<!-- with module Client = Kirin_client -->
```ocaml
let ask client ~key question ~on_word =
  let headers = [ "Authorization", "Bearer " ^ key ] in
  let body = Client.json (`Assoc [ "prompt", `String question; "stream", `Bool true ]) in
  Client.with_response client `POST "https://models.example.com/v1/answers" ~headers ~body
    (fun response ->
      match response.status with
      | `OK ->
        Client.Events.iter
          (fun event -> on_word event.data)
          (Client.Events.of_body response.body);
        Ok ()
      | status -> Error (status, Client.Body.to_string response.body))
```

### Whom to Trust

The certificate of a server is always checked, and nothing turns that off. A server with
a certificate of your own needs its authority:

<!-- with module Client = Kirin_client -->
```ocaml
let client_for_database ~sw ~env pem =
  match Client.Trust.system_and pem with
  | Ok trust -> Client.create ~sw ~env ~trust ()
  | Error why -> failwith why
```

`Kirin_tls.Certificate.generate` keeps such an authority in `kirin-authority.pem`.

A program that opens the URLs of its users, for a preview or a webhook, can be sent to
its own machine or network. A check of the name does not help: it can have another
address a moment later. `allow` is asked about each address, before the connection is
opened:

<!-- with module Client = Kirin_client -->
```ocaml
let client_for_previews ~sw ~env =
  Client.create ~sw ~env ~allow:Client.Address.is_public ()
```

---

## Model Context Protocol

The library `kirin.mcp` has a server for the Model Context Protocol (MCP). With it
a program that works with a language model can use what an application does and
knows. The interface file of `Kirin_mcp` has the details, and
`examples/mcp_server` is a whole server.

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

(* At http://localhost:8000/mcp *)
let () = Kirin.start (Kirin.router (Mcp.routes server ~access:Mcp.anyone))
```

### What a Server Has

| | | Who decides to use it |
|---|---|---|
| `Mcp.tool` | does something and answers with text, pictures, sound or resources | the model |
| `Mcp.structured_tool` | the same with a result in JSON, whose shape the client knows before | the model |
| `Mcp.json_tool` | a tool whose input is a JSON Schema that the application has already | the model |
| `Mcp.resource` | something to read at one address, such as `docs://readme` | the program |
| `Mcp.template` | the same at many addresses, such as `shop://orders/{id}` | the program |
| `Mcp.prompt` | the beginning of a conversation | the user |

Their input is declared as [Typed Input](#typed-input). The model reads the
descriptions of the fields. Only `Mcp.json_tool` gets its arguments as the client
has sent them, and has to check them itself.

The `Error` of a tool is for the model, which can try something else. Input that
does not fit is told to the model in the same way, and the tool does not run. An
exception goes to the log, and the client gets to know no more than that the tool
has failed.

A result of `Mcp.structured_tool` may only have what its `~output` declares.
Anything else is a mistake of the tool, and goes to the log instead of the client.
An object inside of the result decides for itself, with
`Kirin.Schema.obj ~additional:false`.

### Calls

A tool gets the call besides its input. It says who is calling, and takes reports
about the progress:

<!-- with
module Mcp = Kirin_mcp
module Files : sig
  type t
  val of_folder : 'user -> string -> t list
  val import : t -> unit
  val name : t -> string
end
-->
```ocaml
let import =
  Mcp.tool "import" ~description:"Imports the files of a folder"
    Kirin.Schema.(field "folder" (string ()))
    (fun call folder ->
      let files = Files.of_folder (Mcp.principal call) folder in
      let total = float_of_int (List.length files) in
      List.iteri
        (fun i file ->
          Files.import file;
          Mcp.progress call ~total ~message:(Files.name file) (float_of_int (i + 1)))
        files;
      Ok [ Mcp.text "Everything is there." ])
```

A tool runs in a fiber of its own, and may take as long as it needs. When the
client leaves or cancels the call, the fiber is cancelled. This holds for clients
of 2025-11-25 too, although that revision would rather have the work go on: Kirin
does not keep a result for a client that comes back.

### Who May Call

`Mcp.anyone` lets everybody call who can reach the port. Otherwise a function says
who is calling, and the tools get what it returns:

<!-- with
module Mcp = Kirin_mcp
module Users : sig type t val of_token : string -> t option val id : t -> string end
module Orders : sig type t val find : Users.t -> int -> t option end
-->
```ocaml
let by_token =
  Kirin_auth.Auth.bearer (fun token ->
    Option.to_result (Users.of_token token) ~none:Kirin_auth.Auth.Unknown)

let denied : Kirin_auth.Auth.refusal -> Mcp.denial = function
  | Unknown -> Unauthenticated
  | Forbidden -> Answer (Kirin.problem `Forbidden)
  | Answer response -> Answer response

let access =
  Mcp.access ~id:Users.id (fun req ->
    Kirin_auth.Auth.run by_token req |> Result.map_error denied)

let order =
  Mcp.template ~name:"order" "shop://orders/{id}" ~mime:"application/json"
    Kirin.Schema.(field "id" (int ()))
    (fun call id -> Option.map order_document (Orders.find (Mcp.principal call) id))
```

`~id` tells two callers apart. A token has to be meant for this server: check its
audience, not only its signature.

| | The client gets |
|---|---|
| `Unauthenticated` | a 401. It asks for another token, and its user may have to log in again |
| `Insufficient_scope [ "orders:write" ]` | a 403 with the scopes. It asks for a token that has them |
| `Answer response` | this response as it is. It need not have a message of the protocol in it: with the status of an error, HTTP allows any body |

So when nobody can tell who it is, because the database is down for example, that is
an `Answer`, such as ``Kirin.problem `Service_unavailable``. Another token would not
help.

Clients that have to log in first look for the authorization server. `Mcp.access
~oauth` says where it is:

<!-- with module Mcp = Kirin_mcp -->
```ocaml
let oauth =
  { Mcp.resource = "https://shop.example.com/mcp";
    authorization_servers = [ "https://login.example.com" ];
    scopes = [ "orders:read" ] }
```

Then a 401 points to `/.well-known/oauth-protected-resource/mcp`, which the routes
serve too (RFC 9728).

### Which Server

`Mcp.server_for` chooses a server for each request, by who is calling:

<!-- with
module Mcp = Kirin_mcp
module Users : sig type t val is_staff : t -> bool end
-->
```ocaml
let shop =
  let for_everybody = Mcp.server ~name:"shop" ~version:"1.0.0" [ search ] in
  let for_staff = Mcp.server ~name:"shop" ~version:"1.0.0" [ search; refund ] in
  Mcp.server_for (fun user -> if Users.is_staff user then for_staff else for_everybody)
```

What somebody can see in a list and what they can call is the same: for everybody
else, `refund` is an unknown tool. Clients are told that a list is only for the one
who has asked.

This is also how tools come and go while the program runs:

<!-- with
module Mcp = Kirin_mcp
module Plugins : sig val tools : unit -> unit Mcp.feature list end
-->
```ocaml
let current = Atomic.make (server_with (Plugins.tools ()))
let plugins = Mcp.server_for (fun _ -> Atomic.get current)
let reload () = Atomic.set current (server_with (Plugins.tools ()))
```

Make the servers before, and not in the function. `Mcp.server` checks everything
that is in one, and would do so for every request.

A client of `2026-07-28` keeps a list for a minute at most. An older one gets no
word that there is a new list: it sees the new tools when it asks again.

### Between Two Calls

The server keeps nothing from one request to the next. Clients of the older
revisions get a session, but that is only a name: with it, Kirin tells apart two
clients of the same caller when they cancel a call. So clients do not notice when
the program starts again, and behind a load balancer each request can reach another
process.

What has to last longer than a call belongs in the database of the application. One
tool gives out a handle, and another one takes it as an argument:

<!-- with
module Mcp = Kirin_mcp
module Baskets : sig
  val create : owner:'user -> string
  val add : string -> owner:'user -> string -> bool
end
-->
```ocaml
let create_basket =
  Mcp.tool "create_basket" ~description:"Begins an empty basket"
    Kirin.Schema.(return ())
    (fun call () -> Ok [ Mcp.text (Baskets.create ~owner:(Mcp.principal call)) ])

let add_item =
  Mcp.tool "add_item" ~description:"Puts something into a basket"
    Kirin.Schema.(
      let+ basket = field "basket" (string ()) ~description:"The answer of create_basket"
      and+ item = field "item" (string ()) in
      (basket, item))
    (fun call (basket, item) ->
      if Baskets.add basket ~owner:(Mcp.principal call) item then Ok [ Mcp.text "It is in the basket." ]
      else Error "There is no such basket. Begin one with create_basket.")
```

Every call has to check whose handle it is: the model sees it, and it can end up
with somebody else. The handle also works in another conversation.

For the older revisions, the function of `Mcp.access` can read the header
`Mcp-Session-Id` as well, and give it to the tools. A client can send any name
there, so it says nothing about who is calling, and clients of `2026-07-28` send
none.

### What Becomes of a Call

`~on_finished` hears of every call of a tool, a resource or a prompt when it is
over, for logs, metrics and audits:

<!-- with
module Mcp = Kirin_mcp
module Users : sig type t val id : t -> string end
-->
```ocaml
let log (call : Users.t Mcp.finished) =
  let outcome =
    match call.outcome with
    | Answered -> "answered"
    | Failed _ -> "failed"
    | Refused _ -> "refused"
    | Raised _ -> "raised"
    | Cancelled -> "cancelled"
  in
  Kirin.Logger.info "MCP: a call"
    ~ctx:
      [ ("user", `String (Users.id call.principal));
        ("name", `String (Option.value call.name ~default:"unknown"));
        ("outcome", `String outcome); ("seconds", `Float call.seconds) ]

let routes = Mcp.routes shop ~access ~on_finished:log
```

It also hears of a call for a tool that does not exist. `name` is what the
application has declared, and `asked` what the client has sent, which can be
anything. Count by the first: otherwise a client can make up as many metrics as it
likes.

The answer waits until the function returns. What it raises goes to the log, and
changes nothing for the client. The line that the server writes about every request
cannot tell any of this: a tool that has failed is an answer with the status 200.

### Over HTTP

`Mcp.routes ?path ?origins ?on_finished ~access server` serves one address, `/mcp`
by default.

| | |
|---|---|
| Revisions | `2026-07-28`, `2025-11-25` and `2025-06-18`. In the last two, every request after the first one has to name its revision in the header `MCP-Protocol-Version`, or gets a 400 |
| Web pages | from `localhost` only, unless `~origins` says otherwise; others get a 403 |
| Other methods | 405 |
| The answer | JSON; an event stream after 15 seconds, or when there is progress to report |
| Several processes | any one can take any request; only a message that cancels a call has to reach the one where it is running, and clients of `2026-07-28` close the connection instead, or with HTTP/2 the stream |
| When the server [stops](#stopping) | calls that are running have its `grace` to end; then they are cancelled, and the client sees the end of the connection without an answer |

`~path` is the whole path. With `~oauth` the routes also serve an address that
begins with `/.well-known/`, and clients look for that only at the root. So do not
put them into a `Kirin.scope`. `Kirin.through` puts middlewares around them:

<!-- with module Mcp = Kirin_mcp -->
```ocaml
Kirin.router
  (Kirin.through [ limit ] (Mcp.routes server ~access ~path:"/tools/mcp"))
```

`~origins` is `` `Loopback`` for pages from `localhost`, `` `Only [ "https://app.example.com" ]``
or `` `Any``. The pages of the application itself have to be named too: with DNS
rebinding, a page of somebody else looks like one of them.

Pages that may call can read all that they get, also an error, so they need no
`Kirin.cors`. One around the whole application lets no other page call.

### Over stdio

A client can also start the server as a program and talk to it over stdin and
stdout:

<!-- with module Mcp = Kirin_mcp -->
```ocaml
let () =
  Eio_main.run (fun env ->
    Mcp.stdio server ~principal:() ~stdin:(Eio.Stdenv.stdin env) ~stdout:(Eio.Stdenv.stdout env))
```

Nothing else may write to stdout. Kirin does not, and `Kirin.Logger` writes to
stderr. When stdin ends, what is still running is cancelled.

### What Is Not There

A tool cannot ask the client for something in the middle of its work: for an
answer of the user (elicitation), a text of the model (sampling) or its folders
(roots). Nobody is told when a resource or the list of tools changes. Lists come
in one page. There are no log messages for clients, which `2026-07-28` calls
deprecated. An `x-mcp-header` in a JSON Schema, with which clients repeat an
argument in a header, is refused. A tool cannot ask for a token with more scopes:
only the function of `Mcp.access` can, before anything runs. Kirin has no MCP client.

---

## WebRTC

### Signaling

`Kirin.Signaling` lets the browsers in a room find each other. After that they
talk directly, without the server. The interface file has the details, and
`examples/webrtc_chat` is a page that uses it.

<!-- interface of Signaling -->
```ocaml
type t

(** STUN tells a browser its own address, TURN passes its data on. *)
type ice_server = {
  urls : string list;                        (* ["stun:stun.example.com:3478"] *)
  username : string option;
  credential : string option;
}

val create : ?max_peers:int -> unit -> t   (* as many as like *)

(** The response that brings the client into the room, for as long as its
    WebSocket connection lasts. *)
val join :
  ?origins:Websocket.origins ->              (* `Same_host *)
  ?about:Yojson.Safe.t ->                    (* what the others learn about it *)
  ?ice_servers:ice_server list ->            (* none *)
  t -> room:string -> Request.t -> Response.t

val rooms : t -> (string * int) list         (* how many are in each *)
```

`join` is the last step of a handler. Who may come is decided before it:

<!-- with type user = { name : string } -->
```ocaml
let relay = Kirin.Signaling.create ~max_peers:8 ()

let call req =
  match user_of req with
  | None -> Kirin.problem `Unauthorized
  | Some user ->
    Kirin.Signaling.join relay req
      ~room:(Kirin.param "room" req)
      ~about:(`Assoc [ ("name", `String user.name) ])
      ~ice_servers:(turn_servers_for user)
```

Everybody in the room gets `about`, and everybody who comes later, so keep it short. When a
text in it is not UTF-8, `join` raises `Invalid_argument`, and the others notice nothing.

| The browser gets | when |
|---|---|
| `{"type": "welcome", "id": …, "peers": [{"id": …, "about": …}], "iceServers": […]}` | it has come. These are its own id, who is there already, and what `new RTCPeerConnection` takes |
| `{"type": "joined", "id": …, "about": …}` | somebody else has come |
| `{"type": "left", "id": …}` | somebody has gone |
| `{"type": "signal", "from": …, "data": …}` | somebody has sent `data` |

It sends `{"to": …, "data": …}` with the id of another one. `data` is any JSON value:
the offers, answers and candidates are the business of the pages. The one who comes
later calls those in its `welcome`, so that not both begin.

| The code at the end | says |
|---|---|
| 1013 | the room is full |
| 1008 | a message was not as above, or 1 MiB of news about the others is unread |
| 1003, 1009 | a message was binary, or had more than 64 KiB |

While 1 MiB of what a client has sent to others is unread, the server takes no more
from it. A room is in the memory of one process.

### An End in OCaml

`Kirin_webrtc.Peer`, in the package `kirin-webrtc`, wraps `ocaml-webrtc`, for a program that
is one of the two ends itself. It is for experiments: it has no certificate, and does not check that of the
other end. Whoever is on the way between the two can read and change everything, and
browsers refuse the connection.

---

## gRPC

`Kirin_grpc`, in the package `kirin-grpc`, is a thin layer on top of
[grpc-direct](https://github.com/jeong-sik/grpc-direct). Its server is not the one that
serves the pages, so a program with both has two ports:

```ocaml
let greeter =
  Kirin_grpc.(
    service "helloworld.Greeter"
    |> unary "SayHello" (fun request -> "Hello, " ^ request))

let grpc =
  Kirin_grpc.(
    grpc_server () |> add_service greeter |> with_interceptor (logging_interceptor ()))

let () =
  Eio_main.run @@ fun env ->
  (* A signal stops the pages, and then the service has to stop too. *)
  Eio.Fiber.first
    (fun () -> Eio.Switch.run (fun sw -> Kirin.run ~sw ~env ~port:8000 pages))
    (fun () -> Eio.Switch.run (fun sw -> Kirin_grpc.Server.serve ~sw ~env grpc))
```

A handler gets the bytes of the message and returns those of the answer. A library for
Protocol Buffers, such as `ocaml-protoc`, reads and writes them. `examples/grpc_hello` is
the whole program.

---

## GraphQL

`Kirin_graphql`, in the package `kirin-graphql`, answers [GraphQL](https://spec.graphql.org/)
over HTTP: queries, mutations and subscriptions. The interface file has the details.
`examples/graphql_hello` is a whole program.

### A Schema

A schema is made of values. Each field has a function that finds its value, the resolver:

<!-- with
module Users : sig
  val find : 'pool -> string -> 'user option
  val rename : 'pool -> string -> string -> 'user option
end
-->
```ocaml
open Kirin_graphql

type user = { id : string; name : string }

let user =
  obj "User"
    ~fields:
      [ field "id" ~typ:(non_null id) ~args:Arg.[] ~resolve:(fun _ user -> user.id);
        field "name" ~typ:(non_null string) ~args:Arg.[] ~resolve:(fun _ user -> user.name) ]

let query =
  [ field "user" ~typ:user
      ~args:Arg.[ arg "id" ~typ:(non_null id) ]
      ~resolve:(fun info () id -> Users.find info.ctx id) ]

let mutations =
  [ io_field "rename" ~typ:(non_null user)
      ~args:Arg.[ arg "id" ~typ:(non_null id); arg "name" ~typ:(non_null string) ]
      ~resolve:(fun info () id name ->
        match Users.rename info.ctx id name with
        | Some user -> Ok user
        | None -> Error (error ~code:"NOT_FOUND" "There is no such user")) ]

let app pool =
  Kirin.router
    (Kirin.get "/" home
     :: routes "/graphql" (schema query ~mutations) ~context:(fun _ -> pool))
```

`routes` is a list with a route for GET and one for POST. They are routes like all others, so
they can stand in a [scope](#scoped-routes) or behind a middleware, for example one that asks
for a [login](#access).

A resolver gets

- `info`. `info.ctx` is what `~context` has made of the request: who asks, the pool of the
  database. `~context` is called once for each request that is about to run. And
  `info.wants [ "author"; "name" ]` is `true` when the client asks for `author { name }` below
  this field. So a resolver that looks can load with one query what the resolvers below it
  would load with one query each.
- the object that the field belongs to. For the fields of `Query` and `Mutation` that is `()`.
- the arguments, in the order of `~args`.

The fields of an object are resolved one after the other, in the fiber of the request.

| Type | In the schema | The resolver returns |
|---|---|---|
| `string` | `String` | `string option` |
| `non_null string` | `String!` | `string` |
| `list string` | `[String]` | `string option list option` |
| `non_null (list (non_null string))` | `[String!]!` | `string list` |
| `int` | `Int` | `int option`, of 32 bits: clients in other languages read no more. Larger numbers can be a `float`, an `id` or a scalar |
| `float`, `bool`, `id` | `Float`, `Boolean`, `ID` | `float option`, `bool option`, `string option` |
| `enum "Color" ~values` | `Color` | the value of one of the names, as an option |
| `scalar "Date" ~coerce` | `Date` | what `coerce` writes as JSON, as an option |
| `obj "User" ~fields` | `User` | what its fields get, as an option |

<!-- with
open Kirin_graphql
type color = Red | Green
module Date : sig type t val to_iso8601 : t -> string end
-->
```ocaml
let color = enum "Color" ~values:[ enum_value "RED" ~value:Red; enum_value "GREEN" ~value:Green ]
let date = scalar "Date" ~coerce:(fun day -> `String (Date.to_iso8601 day))
```

`schema` looks whether everything fits, and raises `Invalid_argument` with the place when it
does not: an object without the fields of its interface, a default of another type, two
different types with one name. So a mistake stops the program when it starts. A type for
fields and one for arguments can have the same name when they are the same, such as an `enum`
and an `Arg.enum` with the same names.

A schema can be spread over several modules. When no resolver of a module looks at `info.ctx`,
OCaml does not know its type there, and asks for it:
`let user : (Pool.t, user option) typ = obj "User" …`.

### Arguments

The arguments are a list, and the resolver gets their values in the same order:

<!-- with
open Kirin_graphql
module Posts : sig
  val find : 'pool -> tag:string option -> author:string -> first:int -> 'post list
end
-->
```ocaml
let posts =
  field "posts"
    ~typ:(non_null (list (non_null post)))
    ~args:
      Arg.[
        arg "tag" ~typ:string;                    (* tag: String         string option *)
        arg "author" ~typ:(non_null id);          (* author: ID!         string *)
        arg' "first" ~typ:int ~default:(`Int 20)  (* first: Int! = 20    int *)
      ]
    ~resolve:(fun info () tag author first -> Posts.find info.ctx ~tag ~author ~first)
```

There are the same types as above, with `Arg.` before them, and objects:

<!-- with
open Kirin_graphql
module Date : sig type t val of_iso8601 : string -> t option end
type period = { from : Date.t; until : Date.t option }
-->
```ocaml
let date =
  Arg.scalar "Date" ~coerce:(function
    | `String text -> Option.to_result (Date.of_iso8601 text) ~none:"there is no such day"
    | _ -> Error "a date is a text, such as \"2026-12-24\"")

let period =
  Arg.(obj "Period"
    ~fields:[ arg "from" ~typ:(non_null date); arg "until" ~typ:date ]
    ~coerce:(fun from until -> { from; until }))
```

`coerce` is called several times for a value, and before it is certain that the operation
runs. So it should only look at the value.

### Objects That Lead to Others

An object that leads to itself, or two that lead to each other, need `fix`. The functions get
the types that are still being made:

<!-- with open Kirin_graphql -->
```ocaml
let user, post =
  fix (fun recursive ->
    ( recursive.obj "User" ~fields:(fun (_, post) ->
        [ field "posts" ~typ:(list (non_null post)) ~args:Arg.[] ~resolve:posts_of ]),
      recursive.obj "Post" ~fields:(fun (user, _) ->
        [ field "author" ~typ:(non_null user) ~args:Arg.[] ~resolve:author_of ]) ))
```

`Arg.fix` does the same for objects in arguments.

When a field can have one of several objects, its type is an `interface` or a `union`:

<!-- with open Kirin_graphql -->
```ocaml
let pet : (_, [ `Pet ]) abstract_typ =
  interface "Pet" ~fields:(fun _ ->
    [ abstract_field "name" ~typ:(non_null string) ~args:Arg.[] ])

let cat_as_pet = add_type pet cat
let dog_as_pet = add_type pet dog

let pets =
  field "pets"
    ~typ:(non_null (list (non_null pet)))
    ~args:Arg.[]
    ~resolve:(fun _ () -> [ cat_as_pet tom; dog_as_pet rex ])
```

``[ `Pet ]`` is only a mark. With one of its own for each union and interface, the compiler
finds a value that belongs to another one.

### Errors

A resolver that can fail is an `io_field`, and returns a `result`. `code` is for programs, and
the message for people. The client finds both in `errors`, with the path of the field:

```json
{"errors": [{"message": "There is no such user", "path": ["rename"],
             "extensions": {"code": "NOT_FOUND"}}],
 "data": null}
```

| A resolver | The client gets | The log gets |
|---|---|---|
| returns `Error (error …)` | the message, `code` and `~extensions` | nothing |
| raises an exception | `Internal server error`, with the code `INTERNAL_SERVER_ERROR` | the exception with its backtrace, and the name of the field |
| returns what its type does not have, such as `nan`, an `Int` of 40 bits or a text that is not UTF-8 | the same | what is wrong, and the name of the field |

The field is `null` then, and all others still have their values. When its type is `non_null`,
the object around it becomes `null`, or the next one around that which can be. When there is
none, `data` is `null`, and what comes later in the operation does not run any more.

When the client leaves, the resolver is cancelled, as every handler is.

### What Is Checked

An operation is checked against the schema before anything runs. So
`mutation { transfer(amount: 5) nonsense }` transfers nothing. The answer has one problem, the
first that was found, with one of these codes. They are the ones of Apollo Server:

| Code | |
|---|---|
| `GRAPHQL_PARSE_FAILED` | The document cannot be read |
| `OPERATION_RESOLUTION_FAILURE` | It has no operation, or several, and `operationName` does not say which |
| `GRAPHQL_VALIDATION_FAILED` | The operation does not fit the schema, or is too large |
| `BAD_USER_INPUT` | A value in `variables` does not fit its type |

These are the rules, with the sections of the
[specification](https://spec.graphql.org/September2026/#sec-Validation):

- Fields, arguments, directives, fragments, types and variables exist (5.2.1.1, 5.3.1, 5.4.1,
  5.5.1.2, 5.5.2.1, 5.7.1, 5.8.3), and directives stand where they can (5.7.2).
- Their names are there only once (5.2.2.1, 5.4.2, 5.5.1.1, 5.7.3, 5.8.1).
- Every argument has a value of its type, also inside of objects and lists, and none is missing
  that has to be there (5.4.3, 5.6). A variable fits where it is used (5.8.2, 5.8.5).
- A field with an object says which of its fields it wants, and no other field does (5.3.3).
- A fragment is for a type that can be there, and does not contain itself (5.5.1.3, 5.5.2.2,
  5.5.2.3).
- Two fields with one name in the answer are the same field with the same arguments (5.3.2).
- A subscription is for one field (5.2.4.1).

Not checked is that a fragment or a variable is used (5.5.1.4, 5.8.4), what is wrong in an
operation of the document that does not run, and whether two different objects have values of
the same type under one name (a part of 5.3.2), as in
`... on Cat { x: lives } ... on Dog { x: name }`.

What GraphQL has and this server does not: `\u` in the texts of a document (variables have
it), integers of more than 63 bits outside of variables, directives of your own and those at
the definition of a variable, `@specifiedBy`, `@oneOf`, and `locations` in errors.

### How Large an Operation May Be

<!-- with
open Kirin_graphql
val schema : 'ctx schema
-->
```ocaml
let limits = { default_limits with nesting = 20; batch = 10 }
let api = routes "/graphql" schema ~limits ~context:(fun _ -> pool)
```

| Limit | Default | |
|---|---|---|
| `bytes` | 1,000,000 | Bytes of the document. What is long belongs into the variables |
| `fields` | 5,000 | Fields and fragments of the operation. A fragment counts wherever it is used, so a document of 1 KB can have a billion of them |
| `nesting` | 200 | Fields and fragments inside each other |
| `batch` | 0 | Requests in one array, see [below](#http) |

The arguments of an operation have at most 1,000,000 values, inside of at most 64 lists and
objects. A variable counts each time that it is used. The body of a request has the
[limit of all bodies](#limits). Two more limits stop documents that no client needs: very long
names for thousands of fields, and thousands of fields that share their names in the answer.

What a field costs, only the schema knows. A client can ask for an expensive one 5,000 times,
under different names. Lists inside of lists multiply: `friends { friends { friends { name } } }`
with 50 friends each has 125,000 names. So give each list a maximum, and allow fewer levels.

Tools ask a server for its schema. With `~introspection:false` it does not answer that. It
still says how a type is called, with `__typename`. Lists of types inside each other multiply
as well, so there can be two of them, as in graphql-js.

### HTTP

The routes follow [GraphQL over HTTP](https://http-spec.graphql.org/). A POST has `query`,
`operationName` and `variables` as JSON in its body. A GET has them in its query string, with
`variables` as JSON:

```sh
curl localhost:8000/graphql -H 'Content-Type: application/json' \
  -d '{"query": "query ($id: ID!) { user(id: $id) { name } }", "variables": {"id": "1"}}'
```

The client says in `Accept` what it understands. Without this header it gets
`application/json`. The other media type tells it that the errors in a response come from
GraphQL, and not from a proxy on the way. Everything but a 2xx has this one.

| | `application/json` | `application/graphql-response+json` |
|---|---|---|
| Every field has a value | 200 | 200 |
| A field has an error | 200 | 294 |
| The body is not JSON, or the document cannot be read | 400 | 400 |
| No request for GraphQL: no `query`, or one twice, or not a text | 422 | 422 |
| The operation or the variables do not fit the schema, or it is not clear which operation is meant | 422 | 422 |
| A mutation with GET | 405, `Allow: POST` | 405, `Allow: POST` |
| Another method than GET, HEAD, OPTIONS and POST | 405 with `Allow` | 405 with `Allow` |
| `Accept` has none of the two, and no `text/event-stream` | 406 | 406 |
| A POST with another `Content-Type` than `application/json` | 415 | 415 |
| `coerce` of an argument raises an exception | 500 | 500 |

What is wrong with the request itself, and not with its document, has the code `BAD_REQUEST`.

Only a POST runs a mutation, and it needs its `Content-Type`. Other sites can send a GET with
the cookies of a user, by a link for example, and a form can send a text that is JSON, but not
with this type. For a page of another origin there is [CORS](#cors).

An answer has `<`, `>` and `&` as escapes, like those of `Kirin.json`. Whoever reads JSON gets
the same value. A page with [htmx](#htmx) takes every answer for HTML, and finds no element in
these.

Behind [`compress`](#compression), long answers arrive compressed. Events do not, so each of
them arrives when it is sent. An answer has names that the client has chosen, such as `guess`
for `{ guess: me { key } }`, and the client can be a link on another site. Then the length of a
compressed answer can give its secrets away, as the chapter about compression says. Where
answers have secrets, take only POST: `Kirin.post "/graphql" (handler schema ~context)`.

Some clients put several requests into an array. No specification has this, so the server
takes none until `batch` says how many. The answer is an array with each answer in its place,
always `application/json` with 200. The requests run one after the other, and `~context` is
called once for all.

`handler` is what the two routes call. It is there for a schema that depends on the request:

<!-- with open Kirin_graphql -->
```ocaml
let graphql req =
  handler (if is_admin req then for_admins else for_everybody) ~context:user_of req
```

### Subscriptions

A subscription is a field whose value comes again and again. Its resolver gets a function that
sends one, and runs as long as the subscription. A [hub](#hub) tells it what has happened:

<!-- with open Kirin_graphql -->
```ocaml
type message = { room : string; text : string }

let hub : message Kirin.Hub.t = Kirin.Hub.create ()

let say =
  field "say" ~typ:(non_null message)
    ~args:Arg.[ arg "room" ~typ:(non_null id); arg "text" ~typ:(non_null string) ]
    ~resolve:(fun _ () room text ->
      let message = { room; text } in
      Kirin.Hub.publish hub message;
      message)

let message_added =
  subscription_field "messageAdded" ~typ:(non_null message)
    ~args:Arg.[ arg "room" ~typ:(non_null id) ]
    ~resolve:(fun _ room send ->
      let messages = Kirin.Hub.subscribe hub in
      let rec go_on () =
        match Kirin.Hub.next messages with
        | Message message ->
          if message.room = room then send message;
          go_on ()
        | Missed _ -> Error (error ~code:"MISSED_MESSAGES" "Load the room again")
        | Closed -> Ok ()
      in
      go_on ())

let schema = schema query ~mutations:[ say ] ~subscriptions:[ message_added ]
```

What is published before the resolver has called `Hub.subscribe`, the client does not get. So
when it needs all messages, let the resolver subscribe first, and then send those that are
there already.

The answers are [server-sent events](#server-sent-events). A client asks for them with
`Accept: text/event-stream`, by POST or GET:

```
$ curl -N -G localhost:8000/graphql -H 'Accept: text/event-stream' \
    --data-urlencode 'query=subscription { messageAdded(room: "1") { text } }'
event: next
data: {"data":{"messageAdded":{"text":"Hello"}}}

```

This is the "distinct connections mode" of
[graphql-sse](https://github.com/enisdenjo/graphql-sse), whose client does the rest:

```js
import { createClient } from 'graphql-sse';

const client = createClient({ url: '/graphql' });
const query = 'subscription { messageAdded(room: "1") { text } }';
for await (const { data, errors } of client.iterate({ query })) show(data, errors);
```

An `EventSource` of the browser works too, with the document in the query string. It comes back
when a stream ends, so the page has to close it on the event `complete`.

| When | The client gets | The resolver |
|---|---|---|
| the resolver returns `Ok ()` | `complete`, and does not come back | |
| it returns an `Error`, or raises an exception | the error as the last `next`, then `complete` | |
| the client leaves | | is cancelled |
| the client reads slowly | | waits in `send` |
| the server stops | the end of the response without `complete`, so graphql-sse connects again | is cancelled |

A quiet stream sends a line that clients ignore every 15 seconds. Each open one counts in
`max_connections` and in `max_requests`.

A client that takes only events gets the answer to a query or a mutation as one `next` and
`complete`, and so it does with the errors of its document. A client that takes none gets 406
for a subscription. There is nothing for WebSockets.

### GraphiQL

[GraphiQL](https://github.com/graphql/graphiql) is a page to write and send operations. It is
no part of this package, but an application can serve it:

```ocaml
let graphiql = Kirin.get "/graphiql" (fun _ -> Kirin.html page)
```

`page` is this text, which loads GraphiQL from a CDN. It is
[the example of GraphiQL](https://github.com/graphql/graphiql/tree/main/examples/graphiql-cdn)
with the address of the server in it, and with a client for subscriptions:

```html
<!doctype html>
<html lang="en">
  <head>
    <meta charset="UTF-8" />
    <title>GraphiQL</title>
    <style>
      body { margin: 0 }
      #graphiql { height: 100dvh }
    </style>
    <link
      rel="stylesheet"
      href="https://esm.sh/graphiql@6.1.1/dist/style.css"
      integrity="sha384-KeDMfSVZVFRaeCTJ2NGVrOSVIgBXIUJWe9z7Q4A5/OmFnxL+vBmc9TVpxuGxw1YC"
      crossorigin="anonymous"
    />
    <script type="importmap">
      {
        "imports": {
          "react": "https://esm.sh/react@19.3.1",
          "react/": "https://esm.sh/react@19.3.1/",
          "react-dom": "https://esm.sh/react-dom@19.3.1",
          "react-dom/": "https://esm.sh/react-dom@19.3.1/",
          "graphiql": "https://esm.sh/graphiql@6.1.1?standalone&external=react,react-dom,@graphiql/react,graphql",
          "graphiql/": "https://esm.sh/graphiql@6.1.1/",
          "graphiql/setup-workers/esm.sh": "https://esm.sh/graphiql@6.1.1/setup-workers/esm.sh?deps=@graphiql/react@1.2.0",
          "@graphiql/react": "https://esm.sh/@graphiql/react@1.2.0?standalone&external=react,react-dom,graphql,@graphiql/toolkit,@emotion/is-prop-valid",
          "@graphiql/toolkit": "https://esm.sh/@graphiql/toolkit@1.1.0?standalone&external=graphql",
          "graphql": "https://esm.sh/graphql@17.1.0",
          "graphql-sse": "https://esm.sh/graphql-sse@2.6.4?standalone&external=graphql",
          "@emotion/is-prop-valid": "data:text/javascript,"
        },
        "integrity": {
          "https://esm.sh/react@19.3.1": "sha384-ut1U+oIs0ClaOE7uF1+DZAaHVvYvEJZME3mUuqn95yVqQ70a+8u2LN2LD37JgJkO",
          "https://esm.sh/react-dom@19.3.1": "sha384-FKbbSw/nINZRM0ej/iwjfXbJeAZMJdBKqKmn/I+aIM4Io5qupmM8sZJxaJZDO0sv",
          "https://esm.sh/graphiql@6.1.1": "sha384-/2C7E3/C++kYsA6vHawDqLYlw8XnwEZJ6X7d8dOLWGvQn41iZ1Nn/vh3d527scUD",
          "https://esm.sh/graphiql@6.1.1/setup-workers/esm.sh?deps=@graphiql/react@1.2.0": "sha384-Vxg1hc23NywQRYe75CodXIj6iQUgB3UNNbHovpMO/uzw7MTl7ojpXobF6vbpOgx1",
          "https://esm.sh/graphiql@6.1.1?standalone&external=react,react-dom,@graphiql/react,graphql": "sha384-OS+OmqlGoUMyKn0qzN64tmFbX6ALv7melbK79cLHk3KOvY3p+uXLztEkr4GfwB5W",
          "https://esm.sh/@graphiql/react@1.2.0?standalone&external=react,react-dom,graphql,@graphiql/toolkit,@emotion/is-prop-valid": "sha384-mjfCvhesZzz5gzjXdl1z1+9exqoNJfOMjZfbGgc/ZH9oUk8ay611bp9a8ZM7t+PW",
          "https://esm.sh/@graphiql/toolkit@1.1.0?standalone&external=graphql": "sha384-VQouv7Jbhr/7v7hfQat/YlQ7CpyT9La1S8lVwaAdeNIqXIxikDNmScAaPyFBlodE",
          "https://esm.sh/graphql@17.1.0": "sha384-hdUYl3n29QjYvHsW+Ytx5SmSpSVSoLFp2IN/zVmKJCSWHtHWJuoxez3Az1mFbBTC",
          "https://esm.sh/graphql-sse@2.6.4?standalone&external=graphql": "sha384-z89hLGMeDn6uB7SLUeUt0kl2o2ZxE7XlYMXtH+05Y6RG1zXxvEWSQAENy10M63Dc"
        }
      }
    </script>
    <script type="module">
      import React from 'react';
      import ReactDOM from 'react-dom/client';
      import { GraphiQL } from 'graphiql';
      import { createTransport } from '@graphiql/toolkit';
      import { createClient } from 'graphql-sse';
      import 'graphiql/setup-workers/esm.sh';

      const url = '/graphql';
      const transport = createTransport({ url, subscriptionClient: createClient({ url }) });
      const root = ReactDOM.createRoot(document.getElementById('graphiql'));
      root.render(React.createElement(GraphiQL, { transport }));
    </script>
  </head>
  <body>
    <div id="graphiql">Loading</div>
  </body>
</html>
```

The versions are exact, and the browser refuses a file that does not have its hash. But these
are only the first file of each package, and it names others that have none. So this page runs
whatever `esm.sh` sends, with the cookies of everybody who opens it. Leave it out of a server
where people log in, or build GraphiQL into files of your own. Where pages have a
`Content-Security-Policy`, this one needs another.

### Relay

`Kirin_graphql.Relay` has what [Relay](https://relay.dev/docs/guides/graphql-server-specification/)
expects of a server, and other clients know it too: an id that leads to every object, and lists
that come in pages.

<!-- with
open Kirin_graphql
module Users : sig
  val find : 'pool -> string -> 'user option
  val all : 'pool -> 'user list
end
-->
```ocaml
let node, node_field = Relay.node_definitions ()
let user_as_node = add_type node user

let find_node info global_id =
  match Relay.from_global_id global_id with
  | Some ("User", id) -> Option.map user_as_node (Users.find info.ctx id)
  | Some _ | None -> None

let user_connection, _ = Relay.connection_definitions "User" user

let query =
  [ node_field find_node;
    io_field "users" ~typ:(non_null user_connection)
      ~args:(Relay.args ())
      ~resolve:(fun info () first after last before ->
        Relay.(
          connection_from_list (Users.all info.ctx) (get_args first after last before)
          |> Result.map_error to_error)) ]
```

The `id` of a user is `Relay.to_global_id "User" user.id` then. `connection_from_list` cuts a
page out of a list, with at most 1,000 edges (`?max_page_size`). A cursor that it has not made
is an error with the code `BAD_USER_INPUT`. When the list is long, let the database find the
page, and make a `Relay.connection` of it yourself. `examples/relay_app` has a page that uses
this.

### Without HTTP

`execute` is for tests, and for a page that the server makes:

<!-- with
open Kirin_graphql
val schema : 'ctx schema
-->
```ocaml
let answer = execute schema ~ctx:pool {|{ user(id: "1") { name } }|}
(* `Assoc [ ("data", `Assoc [ ("user", `Assoc [ ("name", `String "Ann") ]) ]) ] *)
```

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

<!-- interface of Multipart -->
```ocaml
type limits = {
  max_parts : int;         (* 1000 *)
  max_header_bytes : int;  (* 16 KiB for the header lines of one part *)
  max_field_bytes : int;   (* 1 MiB for one field that is not a file *)
}
```

```ocaml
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
  type t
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
```

```ocaml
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

<!-- with
module Posts : sig
  type t = { revision : int }
  val find : Kirin_db.t -> string -> t
end
-->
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
and `Content-Location`. A `Content-Security-Policy` or an `X-Frame-Options` of the page
belongs there as well, because `Kirin.security_headers` gives a 304 without one its own.
When the function returns one of these that is not in `~headers`, the page goes out
without its tag, and the log says once which one it is. What `Kirin.cache_control` adds
to a group of routes is no problem, because it sees the 304 as well.

`Etag.weak` says that two pages have the same meaning. `Etag.strong` promises the same
bytes. `If-Match` works with a strong one only, and so does a download that goes on
where it broke off.

With PUT, PATCH and DELETE the function runs only if the client named the current
version with `If-Match`, or no version at all. Otherwise the answer is a 412, and the
change of somebody else is not lost:

<!-- with
module Documents : sig
  type t = { version : string }
  val find : Kirin_db.t -> string -> t
  val store : Kirin_db.t -> t -> string -> unit
end
-->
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
  type stats  (* a record of numbers *)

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

<!-- with
module Users : sig
  type t
  val find : Kirin_db.t -> int -> (t, string) result
  val rename : Kirin_db.t -> int -> string -> (unit, string) result
end
-->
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
(** The same with other codings, other media types, or on other domains *)
val Compress.middleware :
  ?codings:Compress.coding list -> ?min_size:int -> ?types:Media_type.table ->
  ?pool:Eio.Executor_pool.t -> middleware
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
`etag`. The files of `Kirin.static` have their compressed forms already, so they stay
outside. There are parts of the plain page only. A client that has the beginning of a
compressed one gets all of it again.

`Compress.middleware ~pool` compresses bodies of more than 64 KiB on another domain.
Without a pool it does so in steps, and other requests go on in between. When the client
leaves, both leave out the rest. `Compress.(encode gzip)` compresses a string.

A page that shows a secret, such as a key, and also text from the request should not be
compressed. It gets shorter when that text is the beginning of the secret, so its length
gives the secret away letter by letter (an attack called BREACH). Send such a page with a
`Cache-Control` like `private, no-cache, no-transform`.

### Other Codings

kirin has gzip, because every browser knows it. The others need a C library, so an
application that has one brings its function along. With the package `zstd` (0.4):

<!-- with module Zstd : sig val compress : level:int -> ?dict:string -> string -> string end -->
```ocaml
let zstd level = Kirin.Compress.coding "zstd" (fun text -> Zstd.compress ~level text)

(* Compressed once, when the program starts *)
let assets =
  Kirin.Static.load_exn ~codings:[ zstd 19; Kirin.Compress.gzip ] ~at:"/assets" "public"

(* Compressed again for each response *)
let compress = Kirin.Compress.middleware ~codings:[ zstd 3; Kirin.Compress.gzip ]

let () =
  Kirin.start @@ Kirin.static assets @@ compress @@ Kirin.etag @@ routes
```

A client gets the coding that it likes best. Browsers like all of theirs the same, so they
get the first one of the list that they know. They ask for `zstd` and `br` with HTTPS only
(Chrome also on `localhost`), so keep `gzip` in the list. A client that has a page or a file
in another of these forms already gets a 304 for that one.

- A higher level takes longer and makes a text smaller. Above 19, zstd may write a large text
  so that a browser refuses it: it would need more than 8 MB to read it (RFC 9659).
- A body of more than 64 KiB is compressed in a thread, or on another domain with `~pool`.
  Other requests go on when the function lets go of the lock of OCaml meanwhile, as this one
  does. As many of these threads work at the same time as the machine has cores, and the next
  body waits in line. The function goes on to its end, also when the client has left.
- When the function raises, the client gets the page as it is, and the log has the exception.
  `Static.load_exn` raises it, so the program does not start.
- For brotli opam has `conf-brotli` only, which looks for the C library. A function of your
  own that calls `BrotliEncoderCompress` is a coding too: `Kirin.Compress.coding "br" brotli`.

---

## Rate Limiting

```ocaml
(** So many requests in so many seconds, for each client *)
val rate_limit : ?key:(Request.t -> string) -> per:float -> int -> middleware
```

```ocaml
let login = Kirin.through [ Kirin.rate_limit 5 ~per:60. ] [ Kirin.post "/login" log_in ]

let () = Kirin.start
  @@ Kirin.rate_limit 300 ~per:60.
  @@ Kirin.router (login @ routes)
```

All requests of a limit may come at once. After that they come back one by one: with 5 in
60 seconds, there is another one every 12 seconds.

A client is an address, or the first 64 bits of an IPv6 address, because every home has
more of those than it could ever use up. Behind a proxy, put `rate_limit` inside of
[`behind_proxies`](#behind-a-proxy), or all clients count as one. Another `key` should be
something that has been checked, such as the user of a session: whoever can make up a new
one for each request has no limit.

Each `rate_limit` counts for itself, from the moment when it is made. So make it once,
and not in a function that is called for every request. The count is kept in the memory
of one process.

The questions of a load balancer should not count: [Health](#health) shows how.

| Header | |
|---|---|
| `X-RateLimit-Limit` | How many requests the client may send |
| `X-RateLimit-Remaining` | How many it still has |
| `X-RateLimit-Reset` | Seconds until it has all of them again |
| `Retry-After` | With a 429: seconds until the next request may come |

With one limit inside of another, as in the example, a response has the fields of the
inner one.

The 429 is a [problem](#error-responses): put `rate_limit` inside `on_problem` to
give it the look of the other errors.

`Kirin.Ratelimit` counts other things than requests:

```ocaml
let attempts = Kirin.Ratelimit.create ~requests:10 ~per:3600.

let log_in req =
  (* ... *)
  match Kirin.Ratelimit.take attempts user_name with
  | Ok _remaining -> check_password user_name password
  | Error seconds -> Kirin.Ratelimit.too_many ~retry_after:seconds
```

### So Many a Day

`Ratelimit.daily` gives everybody the whole limit back when a new day begins, and nothing
before that. So people can be told about it:

```ocaml
(* Until midnight in Seoul *)
let guesses = Kirin.Ratelimit.daily ~requests:40 ~at:(0, 0) ~utc_offset:9.

let routes =
  Kirin.through [ Kirin.Ratelimit.middleware guesses ] [ Kirin.post "/guess" guess ]
```

What costs money for each request, such as a language model, should count in a database.
The count here begins anew with the program, and each process has its own.

Work that several visitors ask for, and that should not begin again so soon, needs no
limit but a cache: see [Once for Each Key](#once-for-each-key).

---

## Database

`Kirin_db`, in the package `kirin-db`, runs statements on PostgreSQL and SQLite through
[Caqti](https://github.com/paurkedal/ocaml-caqti) 2, from 2.2.4 on. In Caqti 3 the modules
have other names, so a program that needs it cannot use this package.

It links no database driver. Add the one you need to your executable and to
your opam file:

```dune
(executable
 (name main)
 (libraries kirin kirin-db kirin-postgresql)) ; or caqti-driver-sqlite3
```

### Connect

Connect once, when the program starts, and pass the database to the handlers:

```ocaml
let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  match Kirin_db.connect ~sw ~env "postgresql://app@db.internal/shop" with
  | Error error -> failwith (Kirin_db.error_to_string error)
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

| Field of `Kirin_db.config` | Default | Meaning |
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

OCaml cannot fork a process that has started a domain. So with `Kirin.Cluster`,
connect in the function that every worker runs, and not before `Cluster.start`.

SQLite gets one connection that stays open, so `"sqlite3::memory:"` keeps its
data until `sw` ends. `statement_timeout` is then the time a statement waits for
another process that has locked the file. SQLite checks foreign keys only after
`PRAGMA foreign_keys = ON`, which you send with `Kirin_db.use` after `connect`.

### Statements

A request is an SQL text with the types of its parameters and of its rows.
Define it once, outside of the handler:

```ocaml
let user_name =
  Kirin_db.find_opt_req Kirin_db.Type.int Kirin_db.Type.string
    "SELECT name FROM users WHERE id = ?"

let unavailable error =
  Kirin.Logger.error "%s" (Kirin_db.error_to_string error);
  Kirin.problem `Service_unavailable ~detail:(Kirin_db.public_message error)

let show_user db id =
  match Kirin_db.use db (fun (module C) -> C.find_opt user_name id) with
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
  Kirin_db.Infix.(Kirin_db.Type.(string ->. unit)) "INSERT INTO users (name) VALUES (?)"

let register db name =
  match Kirin_db.use db (fun (module C) -> C.exec insert_user name) with
  | Ok () -> Kirin.text "Welcome"
  | Error ((`Request_failed _ | `Response_failed _) as error)
    when Caqti_error.cause error = `Unique_violation ->
    Kirin.problem `Conflict ~detail:"This name is taken"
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
  Kirin_db.(find_opt_req Type.(t3 int int int) Type.int)
    "UPDATE accounts SET balance = balance - ? WHERE id = ? AND balance >= ? RETURNING id"

let deposit =
  Kirin_db.Infix.(Kirin_db.Type.(t2 int int ->. unit))
    "UPDATE accounts SET balance = balance + ? WHERE id = ?"

let transfer db ~from ~into amount =
  Kirin_db.transaction db (fun (module C) ->
    match C.find_opt withdraw (amount, from, amount) with
    | Error error -> Error error
    | Ok None -> Error `Not_enough_money
    | Ok (Some _) -> C.exec deposit (amount, into))

let pay db ~from ~into amount =
  match transfer db ~from ~into amount with
  | Ok () -> Kirin.text "Paid"
  | Error `Not_enough_money ->
    Kirin.problem `Conflict ~detail:"Not enough money"
  | Error (#Kirin_db.error as error) -> unavailable error
```

`Ok` commits. An `Error`, an exception and a cancellation roll back. The function
may return errors of its own, here `` `Not_enough_money ``, next to the ones of
`Kirin_db.error`, which `#Kirin_db.error` stands for in a pattern.

A middleware can put each request into a transaction. When the handler raises, takes
too long or loses its client, that is an exception for the middleware as well. An
error that the handler returns is not one, so this middleware looks at the status:

```ocaml
let connection : Kirin_db.connection Hmap.key = Hmap.Key.create ()

let in_transaction db handler req =
  let respond c =
    let ctx = Hmap.add connection c (Kirin.Request.ctx req) in
    let response = handler (Kirin.Request.with_ctx ctx req) in
    if Kirin.Response.status_code response < 400 then Ok response
    else Error (`Refused response)
  in
  match Kirin_db.transaction db respond with
  | Ok response | Error (`Refused response) -> response
  | Error (#Kirin_db.error as error) -> unavailable error

let sign_up req =
  let (module C : Kirin_db.CONNECTION) = Hmap.get connection (Kirin.Request.ctx req) in
  match C.exec insert_user (Kirin.param "name" req) with
  | Ok () -> Kirin.text "Welcome"
  | Error error -> unavailable error

let users db =
  Kirin.through [ in_transaction db ] [ Kirin.post "/users/:name" sign_up ]
```

`~isolation:Kirin_db.Serializable` sets the isolation level on PostgreSQL. SQLite
runs every transaction like that. PostgreSQL may refuse such a transaction
because of another one, and the app has to run it again. `Kirin_postgresql`, which
comes with the driver, tells these errors from others. The pauses give the
other transaction time to end. Until then PostgreSQL would refuse this one again:

```ocaml
let rec serializable ?(pause = 0.01) db f =
  match Kirin_db.transaction db ~isolation:Kirin_db.Serializable f with
  | Error error
    when pause < 1.
         && List.mem (Kirin_postgresql.sqlstate error) [ Some "40001"; Some "40P01" ] ->
    Eio_unix.sleep (Random.float pause);
    serializable ~pause:(2. *. pause) db f
  | result -> result
```

### Migrations

`Kirin_db.Migrate` makes each change to the schema once, in the order of the
versions, and records it in the table `_kirin_migrations`:

```ocaml
let migrations =
  Kirin_db.Migrate.[
    migration ~version:1 ~name:"create_users"
      ~up:"CREATE TABLE users (id INTEGER PRIMARY KEY, name TEXT NOT NULL);
           CREATE INDEX users_by_name ON users (name);"
      ~down:"DROP TABLE users";
    migration ~version:2 ~name:"add_email"
      ~up:"ALTER TABLE users ADD COLUMN email TEXT"
      ~down:"ALTER TABLE users DROP COLUMN email";
  ]

let migrate db =
  match Kirin_db.Migrate.up db migrations with
  | Ok versions -> Kirin.Logger.info "%d migrations applied" (List.length versions)
  | Error { error = Newer_version version; _ } ->
    Kirin.Logger.warn "The database is at version %d already" version
  | Error failure -> failwith (Kirin_db.Migrate.failure_to_string failure)
```

Call it after `Kirin_db.connect` and before `Kirin.run`.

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
  Kirin_db.Migrate.(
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

## Background Work

What a visitor should not have to wait for:

- [after a response](#after-a-response): `Kirin.Request.background`, and with a
  `Kirin.Cache` [once for all who ask](#once-for-each-key)
- [every so many seconds, or once a day](#again-and-again): `Kirin.Schedule`
- [a long computation, a function that blocks, another program](#heavy-work): Eio, with
  a limit
- [what a restart must not lose](#work-that-must-not-get-lost): a table in the database

`examples/background_work` has work after a response, a schedule and heavy work in one
program.

### After a Response

A server that [stops](#stopping) waits for this work as it does for a request. Nothing
limits how long it takes, nor how many of them run at once. This does:

```ocaml
let mails = Eio.Semaphore.make 10

let sign_up ~clock req =
  let user = create_user req in
  Kirin.Request.background req (fun () ->
    with_permit mails (fun () ->
      Eio.Time.with_timeout_exn clock 30. (fun () -> send_welcome_mail user)));
  Kirin.redirect "/welcome"
```

`with_permit` is in [Heavy Work](#heavy-work). An exception, also that of the time limit, is
in the log.

#### Once for Each Key

Each visitor of a page would start the same work again. With a cache, one of them does it
for all:

<!-- with type team = { id : string } -->
```ocaml
let refreshed = Kirin.Cache.create ~default_ttl:60. ()

let refresh ~clock id =
  let too_late () = Eio.Time.sleep clock 30.; Error "no answer within 30 seconds" in
  Kirin.Cache.get_or_set refreshed id (fun () ->
    match Eio.Fiber.first (fun () -> read_scores id) too_late with
    | Ok () -> ()
    | Error why -> Kirin.Logger.error "No scores of %s: %s" id why)

let team ~clock req =
  match find_team (Kirin.param "id" req) with
  | None -> Kirin.not_found ()
  | Some team ->
    Kirin.Request.background req (fun () -> refresh ~clock team.id);
    show team
```

- The visitor does not wait for `read_scores`, and sees what is there already.
- While the scores of a team are read, and for a minute after that, nobody else starts to
  read them. Those of other teams are read at the same time, however many there are;
  `with_permit` limits that.
- A run that has failed counts too. So a site that is down is asked once in a minute, and
  not by each visitor. If the next visitor should try again at once, let the function return
  the `result`, and use `get_or_set_result`: it keeps only an `Ok`.
- An exception is not kept, and is in the log once for each visitor who has come in the
  meantime. That is why `read_scores` returns an `Error`.
- Look first whether there is such a team. Whoever can make up keys could start work for each
  of them.

The cache knows the last 1000 teams (`~max_size`), and each process has its own.

### Again and Again

```ocaml
let old_sessions = Kirin_db.exec_req "DELETE FROM sessions WHERE expires < now()"

let delete_old_sessions db () =
  Kirin_db.use db (fun (module C) -> C.exec old_sessions ())
  |> Result.map_error Kirin_db.error_to_string

let schedule db =
  [
    Kirin.Schedule.every 600. ~name:"read the scores" ~time_limit:60. (read_scores db);
    Kirin.Schedule.daily ~at:(3, 30) ~utc_offset:9. ~name:"delete old sessions" ~time_limit:300.
      (delete_old_sessions db);
  ]
```

```ocaml
let serve ~sw ~env db =
  Eio.Fiber.both
    (fun () -> Kirin.run ~sw ~env (routes db))
    (fun () -> Kirin.Schedule.run ~env (schedule db))
```

| | `every pause` | `daily ~at ~utc_offset` |
|---|---|---|
| Runs | `pause` seconds after its last run has ended | At this time of the day, `utc_offset` hours ahead of UTC |
| The first time | At a random moment of the first minute, or of the first `pause` if that is shorter | The next time it is that late |
| When the clock of the computer is set | Does not notice | Notices within a minute |
| After a failure | In a minute, or after `pause` if that is shorter; then after twice as long each time, up to an hour | The same, and at its time |

Neither runs a function again before its last run has ended. Both cancel a run after
`time_limit` seconds, and write every failure to the log. After SIGTERM nothing begins any
more, and what runs has `grace` seconds, as [requests](#stopping) have. A function that
computes for long holds up the requests too, unless it goes [elsewhere](#heavy-work).

`utc_offset` is the same all year. Where the clocks change for the summer, `daily` runs an
hour off for a part of the year.

What was due while the program did not run is not made up for. So let a function find out
itself what there is to do: all sessions that have expired, not those of today.

#### In One of Several Processes

A program that runs three times, on three machines or with `Kirin.Cluster`, does the
work of its schedule three times. When once is enough, a table in PostgreSQL says when that
was:

```sql
CREATE TABLE last_runs (name text PRIMARY KEY, began timestamptz NOT NULL);
```

```ocaml
let lock =
  Kirin_db.(find_req Type.string Type.bool)
    "SELECT pg_try_advisory_xact_lock(hashtext(?))"

let begin_if_due =
  Kirin_db.(find_opt_req Type.(t2 string float) Type.int)
    "INSERT INTO last_runs (name, began) VALUES (?, now())
     ON CONFLICT (name) DO UPDATE SET began = now()
     WHERE last_runs.began < now() - make_interval(secs => ?)
     RETURNING 1"

let in_one_process db name ~at_most_every work () =
  let ( let* ) = Result.bind in
  let work_if_due (module C : Kirin_db.CONNECTION) =
    let* is_alone = C.find lock name in
    let* begun = if is_alone then C.find_opt begin_if_due (name, at_most_every) else Ok None in
    match begun with
    | None -> Ok ()
    | Some _ -> work (module C : Kirin_db.CONNECTION)
  in
  Result.map_error Kirin_db.error_to_string (Kirin_db.transaction db work_if_due)
```

```ocaml
let read_scores (module C : Kirin_db.CONNECTION) = C.exec insert_score (ask_for_score ())

let schedule db =
  [
    Kirin.Schedule.every 600. ~name:"read the scores" ~time_limit:60.
      (in_one_process db "read the scores" ~at_most_every:540. read_scores);
  ]
```

While one of them works, it has the lock, and the others do nothing. The second statement
notes when the work began, unless that is too recent. When the work has failed, or its
process has ended, PostgreSQL takes both back, and the next one that comes tries. A machine
that lost its power keeps the lock until PostgreSQL misses it, see
[`tcp_keepalives_idle`](https://www.postgresql.org/docs/current/runtime-config-connection.html).

The lock alone would not do: it keeps two processes from working at the same time, but not
one after the other. Without it, the others would wait, each with a connection.

`at_most_every` is a little less than the pause, because the processes do not wake up at
the same moment. For `daily` take half a day.

The work has a connection and a transaction for as long as it takes, so this is for work of
seconds and not of hours.

### Heavy Work

The requests of a core take turns, and a handler lets the others go on where it waits for
Eio. One that computes for a second, or calls a function that waits in its own way, holds
all of them up for a second. Such work goes elsewhere:

| | Where | When the request is cancelled |
|---|---|---|
| A long computation | On another core | It ends where it yields |
| A function that blocks | In a thread | It goes on to its end, and the request waits for that |
| Another program | In a process | It is killed |

Eio has no limit for any of them, so a hundred requests would start a hundred. A semaphore
is one:

```ocaml
let with_permit semaphore fn =
  Eio.Semaphore.acquire semaphore;
  Fun.protect fn ~finally:(fun () -> Eio.Semaphore.release semaphore)
```

A request that waits for a permit uses up its own [time limit](#limits), and gets a 504
in the end.

#### A Long Computation

```ocaml
let computations = Eio.Semaphore.make 2

let on_another_core ~env compute =
  with_permit computations (fun () ->
    Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) compute)
```

```ocaml
let sales ~env orders _ =
  let total =
    on_another_core ~env (fun () ->
      List.fold_left (fun sum order -> Eio.Fiber.yield (); sum +. price order) 0. orders)
  in
  Kirin.text (Printf.sprintf "%.2f" total)
```

- `Eio.Fiber.yield` is where a computation learns that nobody waits for it any more.
  Without it, it goes on to its end, and the request waits for that. On the machines of
  GitHub Actions a yield took about 30 microseconds with macOS, and less than one with
  Linux. So a loop of small steps yields at every thousandth, as in
  `examples/background_work`.
- The permits and the `domains` of the server together should not be more than
  `Domain.recommended_domain_count ()`. OCaml stops all domains at once to clean up memory,
  and one that has no core of its own keeps the others waiting.
- Give the computation values, not the request, a connection or a switch: those belong to
  the domain of the handler. When it needs state that all handlers use, it is the server that
  can go elsewhere, see [Several Domains](#several-domains).
- Each call starts a domain and ends it, which took 0.2 to 1.2 milliseconds on the same
  machines. So leave a shorter computation where it is. If there are many of them,
  `Eio.Executor_pool` has domains that stay. In it a computation goes on to its end when
  the request is cancelled, even if it yields.

#### A Function That Blocks

Functions of C libraries, and those of `Unix`, wait without Eio:

```ocaml
let threads = Eio.Semaphore.make 4
let in_a_thread fn = with_permit threads (fun () -> Eio_unix.run_in_systhread fn)
```

`in_a_thread (fun () -> Printer.print label)` keeps nobody else waiting. Nothing ends such a
call early, so use the time limit that the library itself has.

This is for functions that release the lock of OCaml while they wait or compute, as those
of `Unix` do. A function that keeps the lock holds up its domain from every thread, and all
other domains too, as soon as memory has to be cleaned up. Run it in another program.

#### Another Program

```ocaml
let programs = Eio.Semaphore.make 2

let output_of ~env ~max_size command =
  with_permit programs (fun () ->
    Eio.Switch.run @@ fun sw ->
    let manager = Eio.Stdenv.process_mgr env in
    let output, its_output = Eio.Process.pipe ~sw manager in
    let program =
      Eio.Process.spawn ~sw manager command
        ~stdin:(Eio.Flow.string_source "")
        ~stdout:its_output
        ~env:[| "PATH=/usr/bin:/bin" |]
    in
    Eio.Flow.close its_output;
    let text = Eio.Buf_read.parse_exn Eio.Buf_read.take_all output ~max_size in
    Eio.Process.await_exn program;
    text)
```

```ocaml
(* By what is in it, whatever its name says: "image/png" for example *)
let type_of_file ~env path =
  String.trim (output_of ~env ~max_size:1000 [ "file"; "--brief"; "--mime-type"; "--"; path ])
```

- This raises when the program ends with an error, and when it writes `max_size` bytes or
  more; then it is killed. `Eio.Process.parse_out` is shorter, but keeps all that a program
  writes.
- `command` is a list, and no shell reads it: a name with a space or a `;` is one argument.
  One that begins with `-` is an option, hence the `"--"` before a name that comes from a
  visitor.
- Without `~env` the program gets the environment of the server, with its passwords.
- Without `~stdin` it reads that of the server. `Eio.Flow.string_source text` gives it a
  text; if it ends before it has read all of that, as `head` does, this raises.
- What it writes to its standard error goes to that of the server.
- It is killed with SIGKILL when the request is cancelled. Programs that it has started
  itself go on.

### Work That Must Not Get Lost

`Request.background` and `Schedule` are in the memory of the program. When that ends in the
middle, or loses its power, nobody knows what there was to do.

So write down what must be done for certain: a row in the database, in the same
[transaction](#transactions) as what it belongs to, such as the order and the mail about it.
Work of a schedule that runs every few seconds takes a row with
`SELECT ... FOR UPDATE SKIP LOCKED`, does what it says, and deletes it, all in one
transaction. Several processes can do so at the same time, and each gets other rows. When a
process ends between the work and the end of the transaction, the row is still there, and
the work is done twice. So do it in a way that does no harm then.

---

## Testing

A handler is a function, so a test can call it:

```ocaml
let a_page () =
  let answer = Kirin.Server.answer app (Kirin.Request.make `GET "/users/7") in
  assert (Kirin.Response.status_code answer = 200);
  assert (Kirin.Response.body_to_string answer = "user 7")
```

`answer` is what a client gets, also when the handler raises. With `app req` alone the
test gets the exception.

`Kirin_testing`, in the package `kirin-testing`, is for the rest: several requests that
belong together, time, streams, WebSockets, other servers, and what happens on a
connection. Only tests need it: in `dune-project` it is `(kirin-testing :with-test)`, and
in a `dune` file only their stanza names it:

```lisp
(test
 (name test_shop)
 (libraries shop kirin-testing alcotest))
```

### A Network in Memory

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

`serve` makes a handler the server at an address. `client` and `visitor` are clients as
in [HTTP Client](#http-client), which find it there. Between them is what a program has
in production: the server with its limits, HTTP as bytes, and the client. Only the
network and the clock are made for the test.

| | |
|---|---|
| `T.client t` | a program that asks |
| `T.visitor t` | somebody with a browser, which keeps cookies |
| `T.visitor (T.from "203.0.113.7" t)` | the same from another address |
| `~headers:(T.from_the_site_itself url)` | what a browser adds to a form that the site of `url` sends to itself |
| `~headers:(T.from_another_site ann url)` | the same for a form that a page of another site sends |
| `T.ok result` | the response, or an exception with the text of the error |

Nobody else is there. A request to a server that the test has not made is the error
`Unknown_host`, and nothing leaves the program. What goes wrong is an exception, so every
test framework can run such a function.

After a login over another site a visitor does what a browser does: the request for the
first page has no cookie with `SameSite=Strict`, because the other site has led there.

`from_another_site` adds all cookies of the visitor, also those that a browser leaves out
because of their `SameSite`. Without them the application would not know who that is, and
refuse the form for that reason alone. So this is a test of what else protects, such as
[`Cross_origin.protect`](#requests-from-other-sites).

### Time

The clock goes on when everybody waits. So the month above takes no time, and neither
does a limit that a test waits for.

A test that waits for something that never comes ends too, with an exception: when a week
has passed on the clock without a `T.sleep` of the test.

In `run`, everything that was due until then has happened when `T.sleep` returns.
`T.sleep t 0.` is for work that begins after a response:

<!-- with
module Client = Kirin_client
module T = Kirin_testing
-->
```ocaml
let a_mail () =
  T.run @@ fun t ->
  let mails = ref [] in
  let sign_up req =
    Kirin.Request.background req (fun () -> mails := "Welcome" :: !mails);
    Kirin.empty `Accepted
  in
  T.serve t "http://localhost" sign_up;
  ignore (T.ok (Client.get (T.client t) "http://localhost/"));
  T.sleep t 0.;
  assert (!mails = [ "Welcome" ])
```

When nobody knows how long the work takes, `T.wait_until t (fun () -> !mails <> [])` waits
for it, and raises after a minute without it, or after `~within` seconds. Do not write a
loop for this. One with `T.sleep` never ends when nothing comes, because a test may sleep as
long as it wants to. In one with `Eio.Fiber.yield` the clock stands still.

The pauses before another try of a client (`~retries`) are chosen by chance. `T.client`
chooses the same ones in every run.

A handler that waits for something needs an event loop, also without a server:
`T.run (fun _ -> Kirin.Server.answer app request)`.

### Other Servers

A handler plays the servers that an application asks, and the test decides how they fail:

<!-- with
module Client = Kirin_client
module T = Kirin_testing
module My_app : sig val routes : client:Client.t -> Kirin.handler end
-->
```ocaml
let accounts_that_fail () =
  T.run @@ fun t ->
  T.serve t "https://accounts.example" (fun _ -> Kirin.problem `Service_unavailable);
  T.serve t "http://localhost" (My_app.routes ~client:(T.client t));
  let log_in () =
    let fields = Client.form [ "name", "ann" ] in
    T.ok (Client.post (T.client t) "http://localhost/login" ~body:fields)
  in
  assert ((log_in ()).status = `Bad_gateway);
  T.stop t "https://accounts.example";
  assert ((log_in ()).status = `Bad_gateway)
```

For this the application takes its client as an argument, as `My_app.routes` does.
[`examples/http_client`](../examples/http_client/test.ml) is a program with such tests, and
[`examples/board`](../examples/board/test.ml) one with a database.

A handler always speaks HTTP. With `serve_by_hand` the test writes the bytes itself, so an
answer can also be cut, be nonsense, or never come:

<!-- with
module Client = Kirin_client
module T = Kirin_testing
module My_app : sig val routes : client:Client.t -> Kirin.handler end
-->
```ocaml
let half_a_name () =
  T.run @@ fun t ->
  T.serve_by_hand t "https://accounts.example" (fun flow ->
    Eio.Flow.copy_string "HTTP/1.1 200 OK\r\nContent-Length: 3\r\n\r\nan" flow);
  T.serve t "http://localhost" (My_app.routes ~client:(T.client t));
  let fields = Client.form [ "name", "ann" ] in
  let page = T.ok (Client.post (T.client t) "http://localhost/login" ~body:fields) in
  assert (page.status = `Bad_gateway)
```

The function gets every connection, below HTTP and inside of TLS, and the connection is
closed when it returns. `fun _ -> Eio.Fiber.await_cancel ()` is a server that never
answers.

`stop` ends a server as a signal does, with the `notice` and the `grace` of its config, and
one by hand at once. When it returns, nothing of the server runs any more, so a test can
look at what it did last, or start it anew.

### WebSockets

<!-- with module T = Kirin_testing -->
```ocaml
let an_echo () =
  T.run @@ fun t ->
  T.serve t "http://localhost" (fun req ->
    Kirin.Websocket.upgrade req (fun ws -> Kirin.Websocket.iter (Kirin.Websocket.send ws) ws));
  let ws = T.Websocket.connect t "ws://localhost/" in
  T.Websocket.send ws (Text "hello");
  assert (T.Websocket.receive ws = Some (Text "hello"));
  T.stop t "http://localhost";
  assert (T.Websocket.closed ws = (1001, ""))
```

`connect ~visitor:ann` sends the cookies of a visitor, who also keeps those of the answer. A
page at another address is `connect (T.from "203.0.113.7" t)`. `vanish` is a page that
answers nothing any more, not even a ping.

The exception `Refused` has the answer of a server that does not open the WebSocket. It also
comes for a 101 with which a browser would not open it, for example because the page has
asked for a subprotocol with `~protocols`, and the server has chosen none.

### Byte by Byte

A client that is slow, leaves in the middle or speaks no HTTP:

<!-- with module T = Kirin_testing -->
```ocaml
let half_a_request () =
  T.run @@ fun t ->
  T.serve t "http://localhost" (fun _ -> Kirin.text "hello");
  let c = T.Connection.connect t "http://localhost" in
  T.Connection.send c "GET / HT";
  let start = T.now t in
  assert (T.Connection.await_closed c >= start +. Kirin.Limits.default.head);
  assert (String.starts_with ~prefix:"HTTP/1.1 408 " (T.Connection.received c))
```

`leave` and `reset` end the connection, and with `take_only c 1000` the client takes a
thousand more bytes and then no more.

### With Files and Databases

In `run`, Eio has no files, sockets, processes and threads. A call that needs them raises
`Effect.Unhandled`, which is a 500 when a handler does it. `create` is the same network in
an event loop that has them:

<!-- with
module Client = Kirin_client
module T = Kirin_testing
module My_app : sig
  val create_tables : Kirin_db.t -> unit
  val routes : Kirin_db.t -> Kirin.handler
end
-->
```ocaml
let a_new_user () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let db = Result.get_ok (Kirin_db.connect ~sw ~env "sqlite3::memory:") in
  My_app.create_tables db;
  let t = T.create ~sw ~env () in
  T.serve t "http://localhost" (My_app.routes db);
  let fields = Client.form [ "name", "ann" ] in
  let answer = T.ok (Client.post (T.client t) "http://localhost/users" ~body:fields) in
  assert (answer.status = `Created)
```

The time is the real one there: a limit of a minute takes a minute, and nobody ends a test
that waits for ever. `T.sleep` does nothing but wait, so what was due may still be on its
way when it returns. `T.wait_until` works there too.

### On a Real Port

A browser or `curl` cannot come into a network in memory. For them the server of a test
listens as in production. With port 0 it gets a free one, and `on_ready` says which:

<!-- with
module Client = Kirin_client
module T = Kirin_testing
-->
```ocaml
let on_a_real_port () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let address, set_address = Eio.Promise.create () in
  let stop, set_stop = Eio.Promise.create () in
  let server () =
    Kirin.run app ~port:0 ~stop ~on_ready:(Eio.Promise.resolve set_address) ~sw ~env
  in
  let test () =
    match Eio.Promise.await address with
    | `Unix _ -> assert false
    | `Tcp (_, port) ->
      let url = Printf.sprintf "http://localhost:%d/users/7" port in
      let page = T.ok (Client.get (Client.create ~sw ~env ()) url) in
      assert (page.body = "user 7");
      Eio.Promise.resolve set_stop ()
  in
  Eio.Fiber.both server test
```

### What Is Different from Production

- `Unix.gettimeofday ()` is the time of the computer. `Kirin.Time_compat.now ()` is the one
  of the test, and in a server the real one.
- A `Kirin.Cache` has the clock of the computer too, unless it is made with
  `~clock:(T.env t)#mono_clock`. The caches of pages that Angular, Astro, Qwik, Svelte and
  Vue have rendered always have it, and so do the times in the log.
- In `t` a read gets what one write has left there. A real network cuts and joins where it
  likes. `T.client (T.in_pieces 1 t)` is a client with which every byte comes alone, in both
  directions.
- When a response stops in the middle, a client of HTTP/1.0 without TLS cannot tell it from
  the end. So Kirin resets the connection in production. A `T.Connection` does not see that:
  such a response looks complete there.
- A visitor keeps cookies as a browser does. In everything else it is a program: it sends
  no `Origin` and no `Sec-Fetch-Site` of its own, asks for no compression, speaks HTTP/1.1
  and has no cache.
- No signal comes in `run`, so `Kirin.Schedule.run ~env:(T.env t)` needs its `~stop` there.
  In a daemon of `T.switch t` it ends with the test.
- What an application keeps in a global variable is still there in the next test. What
  `routes ()` makes is new for each.
- There is one domain, whatever `domains` says in the config of a server. What `T.env t`
  runs in another one runs in this one. So a test does not see a mistake that needs two.

---

## High-Performance Modules

### Pool

A pool of connections that several fibers and domains share. It opens
connections when they are needed, up to a limit, and lends each one to one
caller at a time.

<!-- interface of Pool -->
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
  match Kirin_db.connect ~sw ~env "postgresql://app@db.internal/shop" with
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

---

## React Integration

The `Kirin_react` module provides three levels of React integration.

### Level 1: Static Serving

`static_routes` has the files that `vite build` has written, and their `index.html` for
every other path. It reads them when the program starts.

```ocaml
open Kirin_react

let () =
  let routes = Vite.static_routes () @ [
    Kirin.get "/api/users" api_users;
  ] in
  Kirin.start ~port:3000 @@ Kirin.router routes
```

Browsers keep the files that the manifest lists for a year, because Vite puts a hash into
their names. For the others they ask each time, such as the page and the files from
`public/`. Vite writes the manifest with `build: { manifest: true }` in its configuration.

### Level 2: Hydration

Server HTML shell with `__INITIAL_DATA__` for SEO.

<!-- with module Manifest = Kirin_react.Manifest -->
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

<!-- with module Ssr = Kirin_react.Ssr -->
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

<!-- interface of Kirin_react -->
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

<!-- interface of Kirin_react -->
```ocaml
module Meta : sig
  val title : string -> string
  val description : string -> string
  val og : property:string -> content:string -> string
  val twitter : name:string -> content:string -> string
  val canonical : string -> string
end
```

### SSR Configuration

<!-- interface of Kirin_react.Ssr -->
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

<!-- interface of Kirin_react.Ssr -->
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

val stats : t -> stats
```

### Streaming SSR

<!-- interface of Kirin_react -->
```ocaml
module Streaming : sig
  module SSE : sig
    val response : engine:Ssr.t -> url:string -> ?props:Yojson.Safe.t -> unit -> Kirin.Response.t
  end
end
```
