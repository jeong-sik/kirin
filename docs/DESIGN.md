# Kirin 3.0 design

Kirin is a web framework for OCaml 5 on [Eio](https://github.com/ocaml-multicore/eio).
A handler is a function from a request to a response, written in direct style.

This document says what 3.0 is for, what it is made of, and why. It was written
on 2026-12-25. A part that is not built yet says so in the table of
[section 12](#12-order-of-work).

## 1. Goal

3.0 is done when two applications can run on it without an HTTP layer of their
own:

- a server-rendered site: pages, forms, static files, cache headers, PostgreSQL,
  live updates over server-sent events (SSE);
- [masc](https://github.com/jeong-sik/masc): one process with many long SSE and
  WebSocket connections, HTTP/1.1 and HTTP/2, TLS, and an MCP server.

Both were read for what they had to build themselves or work around. What they
needed most was not more features. It was behaviour at the edges: a client that
stops reading, a client that leaves, a body that is cut, a stop signal while
requests are running. So the order of this document is the order of importance:
first the connection, then everything that stands on it.

## 2. Layers

```
kirin.http   Target  Field  Head  Framing  Body  Response   bytes to values, and back
             Hpack  Frame  Field_section                    the same for HTTP/2
             Input  Output  Inbox  Outbox  Timers           waiting for a client, but not forever
             Answer                                         one request, whatever the version
             Http1  Http2  Connection  Listener             the requests of a client; every client
kirin-tls    Flow  Certificate                              between the socket and all of the above
kirin        Request  Response  Router  Middleware          what an application sees
             Sse  Websocket  Static  Forms  ...             built from the line above
```

A layer uses only what is above it. Two rules follow:

- An application never decides how bytes are framed. It returns a body; the
  server writes Content-Length, Transfer-Encoding, Connection and Date.
- `kirin.http` knows nothing of the framework and can be used without it. What
  it needs from outside is a flow, a clock and a function from requests to
  responses. So its tests are scripts of a client on a clock that takes no time.

### Packages

One repository, and one opam package for each part that needs something which others do
not want to install:

| Package | For | Needs |
|---|---|---|
| `kirin` | HTTP/1.1 and HTTP/2, handlers, pages, forms, events, files, sessions, passwords, logs, MCP | eio, yojson and a few small libraries |
| `kirin-tls` | HTTPS | tls, x509 |
| `kirin-client` | requests to other servers | `kirin-tls`, the certificates of the system |
| `kirin-testing` | an application in a test, without a socket | `kirin-client` |
| `kirin-oauth` | logins at another site, signed tokens (JWT) | mirage-crypto-pk and -ec, and so GMP |
| `kirin-db` | PostgreSQL and SQLite, migrations, sessions in a table | caqti |
| `kirin-postgresql` | the driver, and the errors that only PostgreSQL has | `kirin-db`, libpq |
| `kirin-graphql` | a schema of GraphQL as a route | graphql |
| `kirin-grpc` | a server for gRPC | grpc-direct |
| `kirin-webrtc` | a program that is one end of a WebRTC connection | ocaml-webrtc |
| `kirin-browser` | code for the browser in OCaml | js_of_ocaml |

- What is needed is the only reason for a package. htmx, MCP, sessions, and the server that
  brings browsers together for a call need nothing that `kirin` does not have, so they are
  in there.
- The name of a package, of its library and of its module are the same: `kirin-db` is the
  library `kirin-db` and the module `Kirin_db`. Nothing of a package appears in `Kirin`,
  whether it is installed or not.
- Two of these libraries, `grpc-direct` and `ocaml-webrtc`, are not in the public opam
  repository. Without packages every application has to pin them, also one that has never
  heard of gRPC. The opam file of a package says where such a library comes from
  (`pin-depends`), so that nobody has to look for it.
- Optional dependencies of one package (`depopts`) are the other way, and were tried in
  [#70](https://github.com/jeong-sik/kirin/pull/70). Then an application cannot say that it
  needs a part, and `kirin` is built again whenever one of these libraries is installed.
- A test belongs to the package that needs the most. So the tests of `kirin` need no other
  package, and no two packages need each other. The drivers of both databases are there for
  the tests of `kirin-db`, and a program chooses one of them.
- With every pull request CI builds all of them together. Before a merge it also does what a
  user does: it installs `kirin` alone, looks that none of the libraries above has come
  along, and builds the examples outside of the repository.

## 3. The HTTP engine

### Decision

Kirin reads and writes HTTP/1.1 itself. It keeps the types of the `http`
package (method, status, version, headers) and drops `cohttp` and `cohttp-eio`.

### Why cohttp-eio has to go

| What happens | Where |
|---|---|
| A request body can arrive with some of its bytes replaced by earlier ones | `utils.ml:22`, fixed after 6.3.0 |
| A malformed chunk ends the body as if it were complete | `transfer_io.ml:61`, fixed after 6.3.0 |
| A request head may have any size | `server.ml:158`, fixed after 6.3.0 |
| A failed `accept`, such as too many open files, ends the server | `Eio.Net.run_server` |
| No limit on the time for a head, for an idle connection, for a write | |
| Written bytes queue without a limit when a client does not read | [eio#760](https://github.com/ocaml-multicore/eio/issues/760) |
| No access to the connection after a 101, no HTTP/2 | |

The next cohttp release fixes the first three and needs Eio 1.4. One of the two
applications is held at Eio 1.3 by other libraries. The rest are not bugs of
cohttp: it is a library for HTTP messages, and these belong to a server.

### Options

State on 2026-12-25.

| Option | HTTP/2 | Eio 1.3 | Reason for or against |
|---|---|---|---|
| Stay on cohttp-eio | no | until its next release | the table above |
| httpun, h2, gluten | yes | yes | last releases in September 2024; accepts Content-Length next to chunks ([httpun#164](https://github.com/anmonteiro/httpun/pull/164)); no timeouts |
| [navette](https://github.com/ocaml-sdks/navette) | yes | yes | the right shape: no I/O in the core, limits and stall handling tested. The repository is ten days old, has one author and no release, and its API is still being revised. Using it now means a pinned commit with about 7,000 lines of server and 16,500 lines of vendored h2 and httpun |
| Loop of [Spindle](https://github.com/hyphatech/spindle) | no | no | part of another framework; needs OCaml 5.5 and Eio 1.6 |
| **Own HTTP/1.1, types of `http`** | later | yes | chosen |

The loop is where a framework makes its promises: when a handler is cancelled,
what a failed response looks like, who waits for whom. Those promises are the
point of 3.0, so the loop has to be ours. The parser below it is the smaller
part. It is pure, and a second description of the grammar checks it (section 11).

The cost: security fixes in HTTP/1.1 parsing are our work. That is why the
parser refuses what is ambiguous instead of guessing.

### HTTP/2

Decided on 2026-12-26: this is ours as well, in the same library.

An application should not have to know which version a client speaks. A handler is
cancelled when its client leaves, `send` waits for a slow client, a failure becomes a
response: all of that has to be the same, so the same code has to do it. What is left
for a library is the format of the frames and the compression of header fields. Here
is what the libraries for that do. This was read in their sources and not tried:

| | |
|---|---|
| [h2](https://github.com/anmonteiro/ocaml-h2) 0.13.0 | A stream that was reset no longer counts, though its handler still runs, so the limit for streams does not limit the work ([CVE-2023-44487](https://www.cve.org/CVERecord?id=CVE-2023-44487)). A block of header fields may have any size. The handler does not learn that its stream was reset ([h2#279](https://github.com/anmonteiro/ocaml-h2/issues/279)) |
| hpack 0.13.0 | Numbers of any length are read. An entry larger than the table is not in the table, but the encoder refers to it |
| navette | It has the right limits. The reasons against it are those above |

The cost is the same as for HTTP/1.1: security fixes are our work. So it has to pass
[h2spec](https://github.com/summerwind/h2spec), and there are tests for each of the
attacks that such servers have had: rapid resets, resets that the client makes the
server send, CONTINUATION floods, header bombs, and windows that stay at zero.

## 4. One connection

```
      first byte          head complete        handler returned      body sent
idle ───────────▶ reading ─────────────▶ running ─────────────▶ writing ─────────▶ idle
 │ idle timeout      │ refused, timeout     │ failed, timeout     │ failed, stalled   │
 ▼                   ▼                      ▼                     ▼                   ▼
closed            error, closing         error response        cut               or closing
```

1. **One reading of every request.** What two servers could read differently is
   refused with 400 and the connection closes: a bare LF in the head,
   Content-Length next to Transfer-Encoding, repeated or signed lengths, spaces
   before a colon, a Host that is missing or repeated.
2. **The headers say whether there is a body, for every method.** No length and
   no chunks means no body.
3. **A request has one body.** Every copy of the request shares it. It is read
   at most once from the connection, and a read that is cancelled can be
   continued. A failed read says why: too large (413), cut short or malformed
   (400), too slow (408).
4. **What a failure sends depends on what has been sent.** Nothing yet: the
   response that the application has for this failure, or the status alone if
   that fails too. A part of a body: the connection is cut, so that the client
   sees a failed transfer. A body that ends with the connection is cut with a
   reset, because a plain end would make it look complete.
5. **`Cancelled` is a state of a fiber, not of an exception.** Awaiting work that
   someone else stopped raises it too. The server asks
   `Eio.Fiber.is_cancelled`, and treats the exception like any other when the
   answer is no.
6. **A client that leaves cancels its request**, also while the handler waits for
   something else and before it has read the body. To notice, the server reads
   ahead, up to the size of the connection's buffer. It starts a second after
   the request came: most are answered by then and cost nothing. Work that must
   outlive the client belongs in a switch of the application.
7. **The fiber that sends is the fiber that waits.** There is no write queue and
   no second fiber. Data goes to the socket in slices of 64 KiB, and `send`
   returns when the operating system has taken them.
8. **A send that was interrupted is final.** Part of a chunk may be out, so
   nothing can follow it: later sends raise and the connection closes.
9. **What a handler leaves unread** is read and dropped up to 256 KiB, before
   the response is written, because client and server could otherwise wait for
   each other. If more remains, the response says `Connection: close`.
10. **Closing has stages.** The server ends its side, reads what still arrives for
    up to two seconds, and closes. Closing at once would make the operating
    system reset the connection, and a client that is still sending would lose
    the response that tells it why.

An upgrade to another protocol is a kind of response. Its function receives the
connection together with the bytes that were read ahead, the timers of the
server, and a promise that tells it when the server wants to stop.

### WebSocket connections

The application gets whole messages and sends whole messages. These decisions
are behind that.

1. **One fiber always reads.** It reads while the application is busy, so that
   pings get their answer. What it has read waits in a queue that is bounded in
   bytes; when the queue is full it stops reading, and the client has to wait.
2. **Silence counts only while the server listens.** A client is gone when a ping
   had time for an answer and nothing came. A server that has stopped reading
   does not hear the answer, so that time does not count.
3. **The end is the last message.** A client may send something and close at once.
   The application still answers what came before, and learns of the end when it
   asks for the next message. The client gets its Close frame then, or after two
   seconds.
4. **The first to end the connection decides the code.** There is one state that
   only goes forward, so two Close frames cannot be sent.
5. **A frame that has begun leaves, whatever its sender does.** A `send` under a
   timeout may be cancelled, and half a frame would end the connection. So a
   fiber of the connection writes the frame, and the one that asked waits for it.
   This differs from rules 7 and 8, because the frame after next may belong to
   somebody else.
6. **The connection does not wait for the function.** When both sides have said
   goodbye, the TCP connection ends too. The function may finish what it is
   doing, for as long as a handler may take.
7. **A connection belongs to one domain.** Using it from another one raises. A
   lock would make that safe, but would also let one domain wait for the clients
   of another. Domains reach each other through a hub, see section 9.

### HTTP/2 connections

Rules 1 to 6 hold for each request. What is new is that requests share a connection,
and that none of them may hold up the others.

1. **One fiber reads, one fiber writes, and each request has its own.** The fiber that
   reads waits for nobody but the client. It hands out what has arrived and never
   writes itself, so a client that does not read cannot keep the server from
   noticing what it says.
2. **`send` still returns when the operating system has taken the data.** Each
   request has at most one piece that waits to be written. Those that have one take
   turns, 16 KiB at a time. A browser may ask for a hundred pictures at once, and the
   next 64 KiB of each would be a lot of memory. So what has to be read from a file first
   waits for its turn too. At most four requests of a connection have theirs at the same
   time, and one whose window is closed gets none.
3. **Who does not read is found for each request.** The time for a write counts
   while the window of the stream is closed, because only the client can open it. A
   browser may leave one download alone and go on with the others. When it has left
   that one for too long, that one is reset. When the connection takes nothing at
   all, all of it ends, as with HTTP/1.1.
4. **What a client may send without being asked is bounded for each request**: 64 KiB
   until its handler reads the body, 256 KiB from then on. A window opens again when
   the handler has read the bytes, not when they have arrived. For the connection there
   is no tighter bound: a body that nobody reads would use it up and stop all others.
5. **Work counts until it has ended.** A connection has 100 places for requests. A
   place is free as soon as the client may think so: when request and response have both
   ended, or when the client has reset the request. A browser that goes on to the next
   page counts on that. But the handler may still be cleaning up, so there is a second
   bound, for handlers, of twice as many. When it is reached, new requests are refused.
   In this gap, where a stream is gone and its work is not, were the attacks of 2023 and
   2025.
6. **What costs the server work and brings nobody anything is counted**: resets, streams
   that the server has to reset or refuse, requests that break the rules, empty frames,
   settings again and again. A client may do that a thousand times, or twice for each
   place when that is more, because a browser gives up all of its requests when somebody
   leaves a page. Then it may do so 100 times more each second. After that the connection
   ends with ENHANCE_YOUR_CALM. A client that asks for answers, with pings, and takes none has to
   wait: nothing more is read from it.
7. **Header fields are always decoded to the end.** All requests share one table for
   the compression, and one block that is skipped would change the meaning of the next.
   So a head that is too large is decoded without being kept, and gets a 431. A block
   that is too large before it is decoded ends the connection.
8. **An error of one request ends the request, an error in what they share ends the
   connection.** Which is which is in RFC 9113, and h2spec checks it. A request whose
   fields break the rules gets a 400 before its stream ends with PROTOCOL_ERROR, so that
   whoever wrote the client finds out what is wrong.
9. **Stopping is announced twice.** First with a GOAWAY that refuses nothing: the
   client opens its next requests elsewhere. A connection without a request yet gets it
   too. Then with one that names the last request that gets an answer. What came after
   that one, the client may safely repeat.

A place in the middle decides which request is written next. It takes turns now. The
priorities of RFC 9218 would go there, when somebody needs them.

Left out: pushing responses, which Chrome and Firefox have removed, and WebSocket inside
of HTTP/2 (RFC 8441). Browsers open a connection with HTTP/1.1 for a WebSocket when the
server does not offer the other.

Without TLS a server speaks HTTP/2 only when the program says so, and then it knows a
client by its first bytes. A proxy that forwards those bytes without knowing them would
let a client past its rules. The way from HTTP/1.1 through `Upgrade: h2c` is not there:
RFC 9113 calls it deprecated.

### Connections with TLS

[ocaml-tls](https://github.com/mirleft/ocaml-tls) does the protocol: it takes bytes and
gives bytes, and knows nothing of sockets. `kirin-tls` is what lies between that and
Eio, for servers and for clients. It is a library of its own, so that a program behind a
proxy does not carry it.

1. **Records leave in the order of their numbers.** Between encrypting a record and
   its place in the queue nothing can wait. So the answer to a request for new keys
   cannot land in the middle of a response.
2. **A read that is cancelled has lost nothing.** Listening for the end of a
   connection while a handler runs needs that.
3. **A write that is cancelled has done nothing, or it has done all.** Once a text is
   encrypted it has to leave, because the next record counts on it. So such a write
   says how many bytes it took, and does not raise. Whoever sets a time limit for it has
   to ask whether the time is over, and not how the write has ended.
4. **A connection that was cut has not ended.** Without the goodbye of TLS, somebody
   in between may have cut off the rest. The two are told apart.
5. **A handshake is bounded** by the time for the head of a request, and by 256 KiB. The
   length that a client may announce is 16 MiB.
6. **Who does not speak TLS is told so**, with a 400 in plain text. It is mostly a
   browser that was given `http://` for the port of `https://`.

Client and server agree on HTTP/2 or HTTP/1.1 in the handshake (ALPN). Only TLS 1.2 and
1.3 are spoken, and with 1.2 only the ciphers that HTTP/2 allows.

A certificate comes from two files, and the server looks at them once a minute, because
they are renewed every few weeks. It takes a new pair when the pair is good, and says in
the log why when it is not. For development the program can make its own. It is signed by
an authority that is made for it, and whose key is thrown away: a client that trusts it
trusts this one server, and nobody can sign anything else with it.

### A server with TLS

1. **The core does not know the library for TLS.** A server takes a value with two
   functions: one makes a secure connection of a plain one and says which protocol was
   agreed on, the other looks after the certificate as long as the server runs. `kirin-tls`
   makes that value.
2. **A server has one address.** A program that serves HTTPS and sends visitors without it
   to the right place runs two, and one signal stops both. With several addresses in one
   server, each of its settings would raise the question whether it holds for one of them or
   for all.
3. **What a client speaks is settled before its first request**, in one place. Behind it
   the same code answers, and a handler sees a difference only when it asks.
4. **Who has TLS says so.** A request that came over TLS has the scheme `https`. When it
   came from a proxy that the program has named, only what the proxy says counts: that the
   proxy itself uses TLS to talk to the server says nothing about the client.
5. **A handshake that fails is told to somebody**: a line in the log with the reason, and a
   metric that tells a client without TLS from one that has left. A certificate that
   nobody has renewed is an error in the log, not only a surprise for visitors.

Left out: several certificates for several names, certificates of clients, and tickets
with which a client continues an earlier session. A site that needs them has a proxy.

## 5. Time and size limits

Every wait for a client has an end. All of these are settings.

| Limit | Default | Elsewhere |
|---|---|---|
| Idle connection | 75 s | nginx 75 s, Node 5 s and 65 s from version 27 |
| Request head: time | 10 s | nginx 60 s, Apache 20 to 40 s |
| TLS handshake | 10 s, 256 KiB | nginx 60 s |
| Request head: size | 64 KiB, 100 fields | nginx 32 KiB, Node 16 KiB, Go 1 MiB |
| Request body: time | 20 s, and 1 s more for every 500 bytes | Apache: the same |
| Request body: size | 10 MiB | |
| Handler | 30 s, or as the route says | |
| Taking one slice of a response | 60 s | nginx 60 s |
| Unread body to skip | 256 KiB | Go 256 KiB |
| Closing | 2 s | nginx 30 s, Go 0.5 s |
| Open connections | 1,000 | |
| HTTP/2: requests at a time | 100 | RFC 9113 advises 100 or more |
| HTTP/2: unread body of a request | 64 KiB, 256 KiB when it is being read | |

- The idle limit is above 60 seconds because a load balancer that keeps
  connections open for 60 seconds must not be the one that finds them closed.
- A body has a lowest rate instead of a time between two reads. With the second,
  one byte per interval would hold a connection for as long as a client likes.
- Who is waited for pays. The time of a body counts while the server waits for
  the client, not while a handler works between two reads. The time of the
  handler stands still while it waits for the body.
- The limit for writing is per slice, not per response. A bound on the whole
  response would cut a slow download that is making progress.
- What the server can see of a client's reading is how much the operating system
  takes. On Linux a full socket buffer takes more only when about a third of it
  is free. A client that reads less than that within the limit is cut as well.

One fiber per domain checks all deadlines, once per second or more often when a
limit is short. A timer for every read and write would cost a fiber each time.
Deadlines use the monotonic clock. Tests move a mock clock.

### What a server takes on

The limits above are for one client. These are for all of them together, in all domains:

| Limit | Default |
|---|---|
| Requests that are not over | 10,000 |
| Responses that wait for their clients | 256 MiB |

With HTTP/1.1 there are never more requests than connections. HTTP/2 allows a hundred on
each of them, so a bound on connections alone would mean little. A request above the first
limit gets a 503 before its handler runs.

A response is in the memory until its client has taken it. A thousand clients that ask for a
large one and read nothing would hold a thousand of them, for a minute. So the server counts
the bytes that wait:

1. **Who does not read gets less time.** Up to a quarter of the limit a client has the usual
   60 seconds for each slice of 64 KiB. From there on the time goes down, to 2 seconds at half
   of the limit. It gets shorter by half at most each time that the server looks at the
   limits, which is five times in a second. So the ones that have waited the longest are cut
   first, and no more of them than it takes.
2. **A small response counts as well.** It needs little memory, but it keeps the place of a
   request. So the number of responses that wait does the same as their bytes, from a quarter
   to a half of the requests that there may be.
3. **Only when that is not enough, no new work begins.** At the limit a request gets a 503
   before its handler runs. Who is refused takes no place, however long it leaves the 503
   where it is. When as many responses wait as there may be requests, a 503 is too much as
   well, and a request over HTTP/2 only gets REFUSED_STREAM.
4. **A response that is ready is always sent.** The work is done, and may have changed
   something. A client that got a 503 for it would do it again.
5. **A text counts once, however many responses it is in.** A page from a cache and a message
   to everybody in a room are in the memory once, also when several domains send them. The
   server compares addresses, so nobody has to mark anything.

The order matters. A server that refuses work as soon as much of it waits can be stopped by
one client, which asks for as much as there is room for and reads nothing. Here that client
would have to make the server produce 128 MiB of text in every second. The examples in the
documentation of Envoy have the same order: when its memory gets short, it first shortens
timeouts and resets the streams that hold the most, and then it stops accepting requests.

Three things are left:

- **A client that reads slowly.** Who takes 64 KiB in every two seconds keeps its text until
  all of it has left. For 256 texts of one megabyte that is a line of 8 MiB per second, and
  the server is full. No time limit tells such clients from those with a bad line. The way
  out is not to have large texts: of a stream only the next piece is in the memory.
- **What does not count.** A text under 4 KiB, because a request needs more than that itself.
  And the one buffer of 64 KiB that each connection has while it writes, so the number of
  connections is a bound for these.
- **What a program reads from requests** has no limit of its own. It is bounded by the number
  of requests and by the size of a body.

A server that is full also refuses the question whether it is alive. Kubernetes would start
the program again for that, and all of its work would be lost. A list of routes that are
always served would not help, because all connections can be taken as well. So a program
answers such questions with a second server on a port of its own.

## 6. Listening and stopping

- A connection is counted before it is accepted. At the limit new clients wait
  in the queue of the operating system.
- When `accept` fails for lack of descriptors or memory, the server logs it,
  waits and tries again. Network errors of a single connection are skipped.
  Anything else, such as a closed listening socket, is raised.
- The server listens on localhost unless told otherwise. An address that cannot
  be parsed, a port in use and a missing permission are errors with a name,
  before anything is served. Port 0 is allowed, and `on_ready` gets the real one.
- **One domain is the default.** A handler that touches a plain `Hashtbl` is
  wrong on two domains, silently. An application that is ready for more says so.

### Stopping

After SIGTERM or SIGINT the server goes through three steps. Each waits for
somebody else, so each has a limit of its own:

1. **Notice**, for load balancers. Readiness says no, and each connection ends
   with its next response, but nobody is refused. It takes no time unless the
   program asks for it: Kubernetes sends requests for a moment after the signal,
   and Docker does not.
2. **Grace**, for clients. The socket is closed, long streams are told to end, and
   running requests get their responses. A request counts as running until its
   last byte is sent. A connection between two requests ends at once; a new one
   still has two seconds to send its first request, which is probably on its way.
   What is left at the end is cancelled. Some of it cannot be, such as a statement
   that a database has not answered. The server waits one more second for that, says
   so in the log, and goes on without it.
3. **Cleanup**, for the program. `run` returns, and the program closes what it has
   opened. If it does not get through, SIGALRM ends it. The operating system does
   that, so it works also when nothing in the process does.

There are no hooks to register. What has to be closed belongs to a switch, and
what has to be done comes after `run`, where the reader of the program sees it.

A signal is for the whole program. There is one place that listens for it, however
many servers there are, and it stops all of them. A server that begins after the
signal ends at once.

That the server leaves is one promise. Handlers, readiness and connections look at
that promise itself. A fiber that passes the news on would run some time later: a
health check said "stopping" with a 503, and its connection was kept for the next
request.

A second SIGINT ends the process at once: somebody at a keyboard is in a hurry. A
second SIGTERM changes nothing, because some supervisors and terminals send both
signals to say the same thing once.

The program can stop the server itself with a promise. Then the signals are its
own business.

## 7. Requests

- A path is split at `/` first and decoded once per segment. `%2F` inside a
  segment stays a character of that segment. `.` and `..` are refused.
- Query parameters, forms and JSON bodies are described by a value, and the
  result is a typed record or a list of all problems. One description also feeds
  the OpenAPI document.
- A document of GraphQL is read once. Kirin picks the operation, writes its
  fragments out, counts its fields, and gives the library a document with nothing
  else in it. So what was checked is what runs.
- All JSON from outside is read by one function. It accepts what RFC 8259 defines
  and nothing else, up to 128 values inside each other. A schema also refuses a
  name that an object repeats: two readers would take different values.
- The address, scheme and host of a client behind proxies come from forwarded
  headers only when the peer's address is in a declared range. The list of addresses
  is read from its end, as far as the ranges go: what is further to the left, anybody
  may have written. A field for the host is read only when the program names it,
  because many proxies pass on the one of a client unseen.
- No handler that Kirin brings changes something for a GET: a GraphQL mutation and
  one of tRPC need a POST. Cookies with `SameSite=Lax` come along with a link from
  another site, so a GET that changes something can be sent in the name of any user.

### The domain of a handler

With one domain nothing can go wrong with the state of a program: no two handlers touch it
at the same time. But whatever keeps this domain busy keeps all clients waiting, and the
health check with them. With several, every table needs a lock, and one that has none breaks
silently. For a program that has grown up in one domain that is a long way.

There is a step in between. The program calls `Kirin.run` in a domain of its own, and the
state stays where it is. What needs the state goes there:

```ocaml
let owner = Kirin.Owner.here ~sw in
let rooms = Hashtbl.create 16 in

let show req =
  let name = Kirin.param "name" req in
  match Kirin.Owner.run owner (fun () -> Hashtbl.find_opt rooms name) with
  | Some room -> Kirin.json (Room.to_json room)
  | None -> Kirin.not_found ()
```

- `run` is a function call that happens in another domain. Its result comes back, and so does
  its exception. When the client leaves, the function is cancelled, and `run` returns when it
  has ended, because it may use what belongs to its caller. One that has not begun yet is
  taken back at once: a domain that is busy for a minute does not keep a timeout waiting.
- What belongs to a request goes along: its id for the log, the span, and what middlewares
  have provided for code deep in a view.
- `Owner.handler` moves a whole handler, or all routes of a scope. The body is read before,
  since only the domain of the connection can do that. The time limit, `fork` and
  `background` work as ever. A stream that the handler returns runs there too, and each piece
  of it waits until the client has taken it. A WebSocket cannot move, because its messages
  are read from the connection. That is an error, and not a silent change of domains.
- Nobody has to declare which routes are safe elsewhere. A route without the owner runs in
  the domain of its connection, as before.

So a program can start with everything at the owner, and take out what is asked for most.

## 8. Routes

- The most specific route wins, in any order of registration: a literal before a
  parameter, a parameter before the rest of the path. Only routes that have the
  method count, so the way to `POST /users/new` can go through `/users/:id`. Two
  routes for the same requests are an error at startup.
- Patterns are compared with the decoded segments. What a pattern promises is a
  value, `param`, and not an option: a name that is not in the pattern is a mistake
  of the program.
- A path that exists for another method is 405 with `Allow`. OPTIONS is answered
  from the table. HEAD runs the GET route and sends no body. A path that has a
  route but for the slash at its end is sent there with a 308, so that a page has
  one address.
- A group (`scope`) has every path below its prefix, also those without a route. A
  login around `/admin` that is asked only for the pages that exist tells everybody
  which ones exist. A route outside of the group answers there only when it names
  the prefix itself, such as `/admin/help`. One that fits by chance, such as
  `/:page/help`, does not lead past the login. Middlewares for some routes without a
  prefix (`through`) have only these routes.
- Middlewares are applied once, when the group is made. So one that keeps
  something from request to request, such as a limiter, can stand around a group.
- The pattern that was found is in the request afterwards, for whoever counts
  requests by route.

### What a route says about itself

A document for clients (OpenAPI) that somebody writes next to the routes is wrong after the
next change. So a route can say what it reads and what it answers, and the server uses the
same words that the document is made of:

```ocaml
let rename =
  Kirin.Api.put "/users/:id" ~summary:"Gives a user another name"
    Kirin.Api.(
      let+ id = path Schema.(field "id" (int ~minimum:1 ()))
      and+ name = json Schema.(obj (field "name" (string ~max_length:100 ()))) in
      (id, name))
    ~answers:[ Kirin.Api.answer `OK user ]
    (fun (id, name) _req -> ...)

let app =
  Kirin.router (Kirin.get "/openapi.json" (Kirin.Api.document ~title:"Users" ~version:"1" routes) :: routes)
```

- What is read is decoded before the handler runs, with the errors of section 7. So the
  document cannot promise more than the server checks. A parameter of the pattern that is not
  described, or one that is described and not in the pattern, is an error at startup.
- The result is an ordinary route. It goes into scopes and through middlewares, and the document
  has the pattern with all prefixes, because it is made from the list that the router gets.
- What is answered cannot be checked by the compiler: a handler returns any response. So the
  tests do it. `Api.differs` compares a response with what its route says, and around the
  router of a test it does so for each request. In a server nobody pays for that.
- Every error of Kirin is a problem (RFC 9457). The document says so once for each route, and
  not for every status.

FastAPI and Tapir make the document from the declaration of a route as well, and Hono and
utoipa keep both in one place. The other way round, code that is made from a document, needs a
generator in the build, and leaves the document to be written by hand.

### When a handler fails

An exception goes through the middlewares as it goes through any function. The first
design turned it into a 500 at the place where the handler was called, and that
was wrong for every middleware that has to tell the two apart: a transaction was
committed, and a cache kept the 500.

What speaks for the first design is that some middlewares belong to a failure as
well. Without the headers of CORS a page does not learn that there was a 500, and
the log needs a line for it. Those are written with `on_response`. It shows them the
response that the client is going to get, keeps what they make of it, and lets the
exception go on.

For that, the response to an exception is made once, by the first who asks, and kept
with the request together with this very exception. The server sends it in the end.
All middlewares of Kirin that add something to a response are written this way.

A handler has the time that is left for the request, and the limit of the request
stands still meanwhile. So when the handler has used all of it, the middlewares
can still work on the response that says so. When a client has left, nobody waits
for a response, and `on_response` is not called.

## 9. Responses

- `set_header` replaces, `add_header` appends. There is no third function that
  sounds like the first and does the second.
- There are functions for text, HTML and JSON, and one for everything else, which
  takes the content type. `attachment` makes a download of any response.
- A redirect is a 303 unless the handler says another one. After a 302 a browser
  repeats every method but POST: a DELETE that htmx has sent would go to the next page
  as a DELETE, too.
- An error is a status with a reason and no text: `Kirin.problem`. The errors of
  handlers and those of the framework are the same kind of value, and one function
  around them writes the text (`on_problem`). Without it the server does, as a
  small page for a browser and as `application/problem+json` (RFC 9457) for all
  others. An error page keeps the status of the error, whatever it is made of.
  Nothing about an exception reaches the client.
- Conditional requests and ranges are one pure function from the request headers
  and the validators of a response to a decision (RFC 9110, section 13.2.2).
  Static files, handlers and caches use the same one.
- Static files are listed at startup. A URL that contains the hash of its
  content is cached for good; the same file without the hash is revalidated.
- Compression looks at the finished response. It leaves streams, small bodies
  and encoded bodies alone, and always sends `Vary`.
- What other sites may read (`cors`) and what browsers may not do with a page
  (`security_headers`) are two middlewares. Which methods and header fields a page may
  send is not a list in the first one: the routes know that. The second writes
  nothing over what a handler has set.

### HTML in the program

A page is a template, which is a text with tags in it, or a value that functions put
together (`Html`). In both, what a handler puts in is text and cannot become markup.
The second one is for pages that are made of functions, and for the fragments that htmx
asks for.

```ocaml
open Kirin.Html

let row { id; name } =
  li [ a_id ("seat-" ^ id) ]
    [ text name; button [ Hx.delete (Url.path [ "seats"; id ]) ] [ text "Cancel" ] ]
```

- Attributes begin with `a_`, as in TyXML. Otherwise `id`, `name` and `title` would be
  functions exactly where a page has variables with these names.
- `Html.t` is not a string, so nobody can forget to escape one. The way from a string that
  is HTML already is `Html.raw`: a search for that word finds every place that needs a
  second look.
- Values of attributes are always quoted and escaped. An element that has no content,
  such as `br`, takes none: that is a matter of its type. Which element may be inside of
  which is not. TyXML checks that as well, with types that name every allowed element.
- An address that is a program (`javascript:`) becomes one that leads nowhere, as in
  React, Angular and Elm. Its scheme is read as a browser does it, which ignores line
  breaks in the middle of the word.
- `Url.path` puts an address together from parts that may contain anything.
- Data for a script has a function of its own, because inside of `<script>` other rules
  apply than in the rest of a page. There is none for event handlers (`onclick`). They
  are programs, too, and a `Content-Security-Policy` that names the scripts of a page
  does not run them.
- What htmx needs are attributes for `Html` and functions for its header fields. The
  functions that made whole elements from strings go, and with them those that put
  programs for Hyperscript and Alpine together: a value inside of a program cannot be
  escaped by somebody who does not know where in the program it is.

### Many clients on one stream

A hub keeps the last messages in one place, 1,000 unless told otherwise, and a
subscription is a position in them. It works for WebSocket connections and event
streams, and from every domain.

The usual design is a queue for each subscriber. Then somebody has to decide what
happens when one is full, and somebody has to remove the queue of a client that
has left. With positions neither question comes up:

- Publishing waits for nobody. It writes one entry, however many follow.
- A subscriber that leaves has nothing to give back, so nothing can be forgotten.
- Being too slow and coming back too late are the same case: the hub no longer
  has the next message. The subscriber is told how many it has missed, and
  decides what that means.

What it costs: the memory for the last messages is taken also when nobody
follows, and one busy topic moves the others in the same hub out sooner.

An event stream on top of it (`Sse.follow`) needs two functions from the
application: how things are now, and how one message changes that. A new client
gets the first and then the second for each message. One that comes back with
`Last-Event-ID` goes on where it was. One that has missed something gets the
first again. The subscription begins before the state is read, so no change is
lost in between.

A line every 15 seconds keeps proxies from closing a quiet stream, and finds
clients that are gone. When the server stops, the streams end and the browsers
come back.

A hub reaches one process. Several processes need a broker between them, such as
`LISTEN`/`NOTIFY` of PostgreSQL, whose messages each process publishes in its own
hub.

### From one client to another

Two browsers that want to talk directly (WebRTC) need somebody to pass on a few
messages first. A hub is the wrong tool for that: it is for what everybody gets, and
it forgets what is old. An offer is for one browser, and without it there is no call.

So the relay forgets nothing that is for somebody who is there, and bounds what it
holds by the one who sends: while 1 MiB of what a client has sent is unread, the
server takes no more from it. A browser that does not read holds up only those who
send to it.

## 10. Security defaults

- Cookies are declared once, with their attributes, and signed ones carry their
  name in the signature. `Secure` and `HttpOnly` are on unless turned off.
- Requests that change something are checked by `Sec-Fetch-Site` and `Origin`.
  A site needs no token in each form for browsers that send these headers.
- Templates and HTML builders escape by default. JSON inside a script element
  has its own function.
- A rate limit keeps one point in time for each client: when all that it has used
  will be there again. There is no window whose end a client could wait for, to send
  twice as much around it. Of an IPv6 address the first 64 bits count, because one
  home has all addresses that begin with them.
- Text of exceptions and of database errors goes to the log and never to a
  client.

## 11. How we know

| Question | Check |
|---|---|
| Does the parser accept exactly the grammar? | the grammar written a second time as regular expressions, compared on generated input |
| Does the result depend on how bytes arrive? | the same input cut at random places |
| Does a slow or leaving client get what section 4 says? | a scripted connection on a mock clock; the test fails at once when the server waits for something that never comes |
| Does it hold on a real socket? | loopback tests on Linux and macOS, OCaml 5.2 and 5.4 |
| Would a test notice the bug it is for? | the bug is put in and the test has to fail |
| Do others read it the same way? | with every pull request: Autobahn, h2spec, the conformance suite of MCP, Node and curl with HTTP/2, and three pages in a browser that call each other; later Http11Probe |
| Is a case forgotten, or an example out of date? | one job compiles the whole repository with warnings as errors |

A bug is fixed together with a test that failed before.

## 12. Order of work

| Step | Content | State |
|---|---|---|
| 0 | Response framing on the current engine | [#155](https://github.com/jeong-sik/kirin/pull/155) |
| 1 | `kirin.http`: target, fields, head, framing, body | [#157](https://github.com/jeong-sik/kirin/pull/157) |
| 2 | `kirin.http`: response, timers, connection, listener | [#158](https://github.com/jeong-sik/kirin/pull/158) |
| | Kirin on top of it, `cohttp` removed | [#159](https://github.com/jeong-sik/kirin/pull/159) |
| 3 | Start, stop, readiness | [#166](https://github.com/jeong-sik/kirin/pull/166) |
| 4 | Router, errors | [#169](https://github.com/jeong-sik/kirin/pull/169) |
| | Clients behind proxies, rate limits | [#171](https://github.com/jeong-sik/kirin/pull/171) |
| | CORS, security headers | [#172](https://github.com/jeong-sik/kirin/pull/172) |
| | Nothing changes by a GET: GraphQL, tRPC | [#174](https://github.com/jeong-sik/kirin/pull/174) |
| | Response headers, redirects, content types | [#184](https://github.com/jeong-sik/kirin/pull/184) |
| | Host names, limits for a day, settings, XML | [#187](https://github.com/jeong-sik/kirin/pull/187) |
| 5 | WebSocket | [#160](https://github.com/jeong-sik/kirin/pull/160) |
| | Event hub, event streams | [#161](https://github.com/jeong-sik/kirin/pull/161) |
| | Signaling for WebRTC | [#173](https://github.com/jeong-sik/kirin/pull/173) |
| 6 | TLS connections, certificates | [#177](https://github.com/jeong-sik/kirin/pull/177) |
| | HTTP/2: frames, compression, windows | [#180](https://github.com/jeong-sik/kirin/pull/180) |
| | HTTP/2 connections | [#182](https://github.com/jeong-sik/kirin/pull/182) |
| | A server with both | [#183](https://github.com/jeong-sik/kirin/pull/183) |
| 7 | Test client on an in-memory connection | [#186](https://github.com/jeong-sik/kirin/pull/186) |
| 8 | HTML in the program, htmx | [#185](https://github.com/jeong-sik/kirin/pull/185) |
| 9 | What a server takes on | [#188](https://github.com/jeong-sik/kirin/pull/188) |
| 10 | The domain of a handler | [#189](https://github.com/jeong-sik/kirin/pull/189) |
| 11 | What a route says about itself | [#191](https://github.com/jeong-sik/kirin/pull/191) |
| 12 | One package for each optional part | [#193](https://github.com/jeong-sik/kirin/pull/193) |

Other parts do not depend on the engine and are built next to it: cookies and
passwords ([#162](https://github.com/jeong-sik/kirin/pull/162)), typed input
([#163](https://github.com/jeong-sik/kirin/pull/163)), templates and
translations ([#164](https://github.com/jeong-sik/kirin/pull/164)), the database
pool with migrations ([#165](https://github.com/jeong-sik/kirin/pull/165)), the MCP
server ([#167](https://github.com/jeong-sik/kirin/pull/167)), sessions and logins
([#168](https://github.com/jeong-sik/kirin/pull/168)), static files, caches and
compression ([#170](https://github.com/jeong-sik/kirin/pull/170),
[#190](https://github.com/jeong-sik/kirin/pull/190)), work on a schedule
([#178](https://github.com/jeong-sik/kirin/pull/178)), logs, metrics and traces
([#179](https://github.com/jeong-sik/kirin/pull/179)), and an HTTP client
([#181](https://github.com/jeong-sik/kirin/pull/181)).

## 13. Not decided

- **Front-end adapters.** Which of them stay. They need nothing more than `kirin`, so until
  then they are libraries in its package.
- **Eio 1.4 as the lowest version**, once both applications can use it.

## Sources

Read from 2026-12-25 to 28.

- HTTP semantics [RFC 9110](https://www.rfc-editor.org/rfc/rfc9110), HTTP/1.1
  [RFC 9112](https://www.rfc-editor.org/rfc/rfc9112), problem details
  [RFC 9457](https://www.rfc-editor.org/rfc/rfc9457)
- HTTP/2 [RFC 9113](https://www.rfc-editor.org/rfc/rfc9113), its compression
  [RFC 7541](https://www.rfc-editor.org/rfc/rfc7541), TLS 1.3
  [RFC 8446](https://www.rfc-editor.org/rfc/rfc8446)
- Attacks on servers for HTTP/2: rapid resets
  ([CVE-2023-44487](https://www.cve.org/CVERecord?id=CVE-2023-44487)), CONTINUATION floods
  ([VU#421644](https://kb.cert.org/vuls/id/421644)), resets that the client makes the
  server send ([VU#767506](https://kb.cert.org/vuls/id/767506))
- What Envoy does when its memory is short: its
  [overload manager](https://www.envoyproxy.io/docs/envoy/v1.34.3/configuration/operations/overload_manager/overload_manager).
  Clients that open their windows and do not read:
  [CVE-2019-9517](https://github.com/Netflix/security-bulletins/blob/master/advisories/third-party/2019-002.md)
- cohttp [6.3.0](https://github.com/mirage/ocaml-cohttp/tree/v6.3.0/cohttp-eio/src)
  and its [unreleased changes](https://github.com/mirage/ocaml-cohttp/blob/3195c99af261249b1e0c623d610d5d16d199316a/CHANGES.md)
- What a browser does after a redirect: the
  [Fetch standard](https://fetch.spec.whatwg.org/#http-redirect-fetch). Addresses that are
  programs: [React](https://github.com/facebook/react/blob/main/packages/react-dom-bindings/src/shared/sanitizeURL.js),
  [Angular](https://github.com/angular/angular/blob/main/packages/core/src/sanitization/url_sanitizer.ts),
  [Elm](https://github.com/elm/virtual-dom/blob/master/src/Elm/Kernel/VirtualDom.js); Go
  [allows three schemes](https://github.com/golang/go/blob/master/src/html/template/url.go)
  instead
- navette at [45a2d977](https://github.com/ocaml-sdks/navette/tree/45a2d977780c646c916c9db0e2ee22c5ffc15769)
- Defaults of [nginx](https://nginx.org/en/docs/http/ngx_http_core_module.html),
  [Apache](https://httpd.apache.org/docs/2.4/mod/mod_reqtimeout.html),
  [Go](https://github.com/golang/go/blob/master/src/net/http/server.go) and
  [Node](https://github.com/nodejs/node/blob/main/doc/api/http.md)
