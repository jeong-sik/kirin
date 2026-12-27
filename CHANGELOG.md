# Changelog

All notable changes to Kirin will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

Source-incompatible changes and their migrations are listed in
[BREAKING-CHANGES.md](./BREAKING-CHANGES.md#unreleased).

### Security
- **Server**: clients that ask for much and read nothing do not fill the memory any more. When 64 MiB or 2,500 responses wait for clients, they begin to have less time for the next 64 KiB, and with twice as much it is 2 seconds instead of 60. A request gets a 503 before its handler runs when 256 MiB wait (`max_unsent`), or when there are more than 10,000 requests at the same time (`max_requests`). (#188)
- **Host names**: `Kirin.hosts [ "localhost" ]` lets a server answer to its own names alone, and everybody else gets a 421. It stops the page of somebody else whose host name leads to the server a moment later (DNS rebinding): for a browser that page is from this site, so `cors`, `Cross_origin.protect` and the origins of a WebSocket let it pass. (#187)
- **Rate limit**: when more than 100,000 clients have come, those who have been away for the longest time are forgotten. Before, whoever could make up keys could fill the memory until their time was over. (#187)
- **MCP**: a request is checked before anything runs: which web page it comes from, who is calling, its media type and its revision of the protocol. Before, tools ran for anybody, and any web site could call the server on the computer of a visitor. What a tool raises goes to the log, and the client gets a fixed text. (#94, #167)
- **MCP**: only the one who has started a call can cancel it, in the same session. Before, all clients of a process shared one session. (#167)
- **Qwik, Astro**: a worker response that fails to decode returns the fixed message `"Worker response parse error"` (Qwik batches: `"Worker batch response parse error"`). The exception is logged server-side. (#95)
- **TanStack**: `Handler.default_error_handler` logs the exception and returns a 500 without the exception text. `create_handler` passes handler exceptions to `config.error_handler` and re-raises `Eio.Cancel.Cancelled`. (#96)
- **Password**: a salt is 32 bytes from `/dev/urandom` instead of a hash of the time, `Random.int` and the PID. (#97)
- **Password**: the cost of a hash does not depend on the length of the password. Before, every iteration hashed the whole password again: with 1 MB an iteration took 6,900 µs of CPU time, with 8 bytes 2.5 µs, so one request could keep a core busy for more than an hour. Now it takes 1.2 µs for both (Apple M3 Max, OCaml 5.4.0). (#162)
- **Password**: `hash` and `verify` take an `Eio.Executor_pool.t` and compute there. Before, a login stopped every other request of its domain for more than a second of CPU time. (#162)
- **Random values**: the ids of WebRTC peers are 24 hex characters from `/dev/urandom`. The React CSP nonce uses 16 bytes from `/dev/urandom`. The new `Kirin.Secure_random` (`random_bytes`, `random_string`, `random_base64url`, `random_hex`) backs these values, the auth module and MCP session ids. (#98)
- **GraphQL**: a value that nests deeper than 64 levels is refused. (#101)
- **Requests from other sites**: `Cross_origin.protect` refuses what a page of another origin makes a browser send, by `Sec-Fetch-Site` and `Origin`. Forms need no token. It takes the place of `Kirin_auth.Csrf`, whose tokens held the id of the session in readable form, were refused for the session ids of Kirin itself, and could not be in a form with files. (#168)
- **Auth**: a 401 says in `WWW-Authenticate` how to log in, and never why a token was refused. What a handler behind a check answers gets `Cache-Control: private, no-store`, unless it keeps shared caches out by itself. Before, nothing kept the page of one user out of them. (#168, #104)
- **Static**: names that start with a dot, such as `.env` and `.git/config`, are not shown, unless `~hidden` names them. A link that leads out of the directory is not followed. Before, both were sent. (#107, #170)
- **React**: `static_routes` shows the build with `Kirin.Static`. Before, it showed every file of the directory, also `.env` and what a link in it leads to, and browsers kept each of them for a year, also `index.html`. (#170)
- **Angular**, **Astro**, **Qwik**: `Handler.serve_static` and the pages that were made before come from `Kirin.Static`. Before, a path with `..` that the program had decoded led out of the directory, and names that start with a dot were shown. (#170)
- **Angular**: the pages that the engine makes have `Cache-Control: private, no-cache`, unless the configuration has another policy. Before, the default was `public, max-age=3600`. The engine gets the cookies of the request, so a CDN could have shown the page of one user to others. (#170)
- **htmx**: the elements of a page come from `Kirin.Html`, where a string is a text and cannot be HTML. Before, `kirin.htmx` put HTML together from strings and escaped nothing, so a form that showed again what somebody had typed could run a script. The forms of `Form.form` had no method and no address: until htmx had loaded, the browser put what was typed, a password too, into its address bar. (#185)
- **htmx**: `Kirin_htmx.only_html` around the router lets htmx have HTML, and nothing else. htmx reads every answer as HTML, whatever its type is, and runs the scripts in it: a click on a link inside of `hx-boost` puts a file into the page that somebody has uploaded, and that the browser would only save. (#185)
- **htmx**: `Kirin_htmx.config` takes `hx-swap-oob` only at the top of an answer. By itself, htmx also looks for it inside of HTML that somebody else has written, and `hx-disable` around that does not stop it. (#185)
- **React**: nothing in a text can end the script that `Meta.json_ld`, `Streaming.suspense_complete_script` and `Progressive.hydrate_script` make, and `Streaming.html_start` escapes the title and the addresses. Before, `</script>` in a product name was enough. (#185)
- **Remix**, **Vue**, **Solid**, **Svelte**, **Astro**, **Preact**, **Alpine**, **TanStack**: a value that they write into a page for its scripts cannot end the script, or the attribute with the props of a component. Before, many places wrote the JSON as it is, among them the handler of Remix, and `</script>` in a title from the database ran a program in the browser of everyone who opened the page. In Vue, Solid and Svelte the state of a page is JavaScript that the browser takes. Before, the quotes around its texts were escaped too, and the browser refused the script. The props of Lit elements escape their values too. (#185)
- **WebSocket**: a handshake from a web page of another host gets a 403, unless `~origins` lets it in. A browser sends the cookies of its user along, whatever page asks. (#160)
- **Cookie**: `Cookie.make` declares a cookie with its attributes, and `set`, `get` and `delete` take that declaration. Before, `delete` did not know the domain, so a cookie with a domain or with a `__Host-` name stayed in the browser, and a logout logged nobody out. `make` raises `Invalid_argument` for a declaration that no browser would honour. (#109, #162)
- **Cookie**: every byte that a cookie cannot carry is escaped, and any value comes back unchanged. Before, `;` was sent as it is, so whoever chose the text of a value could add attributes such as `Domain` to the cookie. (#162)
- **Cookie**: cookies are `Secure` unless they are declared with `~secure:false`. (#162)
- **Signed cookies**: `Cookie.Signed` signs the name, the time and how long the value is valid (`valid_for`) together with the value. Before, the signature covered the value only: what an app signed for one cookie was accepted under any other name, and a stolen login cookie was valid until the key changed. The key is a value instead of a global, and `key ~previous` replaces it without logging anyone out. (#162)
- **Signed cookies**: when a request carries the name more than once, `get` takes the valid value that was set last. Before, it read the first cookie only, so a cookie that another subdomain planted could hide the real one. (#162)
- **ETag**: `If-Match` uses strong comparison, so a weak tag on either side does not match. `*` still matches. `generate` hashes with SHA-256 instead of MD5. (#111)
- **Session**: the server ends a session some time after its last request, and some time after its start. Before, a copied cookie was good until the program stopped, unless the application did something about it. The store keeps a hash of the id, so a copy of the store opens no session, and every login gets a new id. An id counts only for the kind of session that it was made for. The cookie is named `__Host-session`, so another subdomain cannot set it. (#168, #162)
- **OAuth2**: a login checks the `state`, the PKCE verifier, and the issuer, audience, times and nonce of the `id_token`. A callback counts once. An e-mail address comes with whether the provider has verified it. The cookie has a `__Host-` name, so another subdomain cannot log a user in to the account of an attacker. (#168, #162, #136, #115)
- **JWT**: `Jwt.verify` is told the keys, the issuer and the audience. It refuses a token without an end, one with a claim twice, and one with an extension that it does not know. Keys have the length of the hash or more. Before, `decode` accepted a token for another application, an empty secret, and an `exp` in a text, which then never ended the token. (#168, #116)
- **Response headers**: `Response.make`, `set_header`, `add_header`, `data`, `redirect` and `stream` raise `Invalid_argument` when a header name or value has a character that HTTP does not allow there, such as a line break. The server checks every response and answers 500 instead of sending such a header. (#118)
- **SSE**: `event` and `with_id` raise `Invalid_argument` on CR or LF. `encode` splits `data` on CR, LF and CRLF. `Sse.event` is a private record. The Vue, Solid, Svelte, tRPC and React adapters write SSE through `Sse.encode`. (#126)
- **GraphQL**: only a POST runs a mutation. Before, `introspection_handler` and a GET to `middleware` ran any operation, so a link or an image on another site could change something with the cookies of a user. (#174)
- **GraphQL**: of two operations with one name none is run. Before, the last one ran, so a check of the first one said nothing. (#174)
- **GraphQL**: an operation that would keep the server busy is refused before anything runs. It has at most 5,000 fields and fragments with its fragments written out, at most 200 of them inside each other, and a document at most 1,000,000 bytes. How many values its arguments have together, with a variable counted each time that it is used, and how often two fields are compared has a limit too. An application can set the first three. Before, the time to look through fragments that use each other doubled with each of them, and 60 of them fit into 3 KB. (#174, #199)
- **GraphQL**: an answer has `<`, `>` and `&` as escapes, like those of `Kirin.json`. htmx takes every answer for HTML, and before, a text in one could become an element of the page. (#199)
- **JSON bodies**: `Kirin.validated`, `Kirin.Input.json`, GraphQL and tRPC answer 415 to a POST whose `Content-Type` does not say that it is JSON. Before, a form on another site could run a mutation with the cookies of a user: with `enctype="text/plain"` it can send a text that is JSON. New `Request.media_type`. (#174)
- **tRPC**: a GET runs no mutation. It gets 405 with `Allow: POST`. (#174)
- **CORS**: all origins together with credentials raise `Invalid_argument`. Before, they let every page on the web read responses with the cookies of its user. (#172)
- **Rate limit**: who a client is comes from `Request.client`: the address of the connection, or the one that a proxy named in `behind_proxies` has seen. Before, it was the first `X-Forwarded-For` entry, which any client can write, so a client could have a new limit for each request or use up that of someone else. Of an IPv6 address the first 64 bits count. (#125, #171)
- **Rate limit**: each `rate_limit` counts for itself. Before, all of them shared one count for each client, so a request to a page with a generous limit filled the strict one of the login up again. (#171)
- **GraphQL Relay**: `connection_from_list` returns `Error` for a cursor it did not issue, a cursor outside the list, and a negative `first` or `last`, instead of reading a bad cursor as index 0. `first` and `last` are clamped to `?max_page_size` (default `default_max_page_size`, 1000). New `connection_error` and `to_error`. (#114, #199)
- **Multipart**: a form is read by the grammar of RFC 2046, and what goes wrong is a typed error with a status. Before, a form that was cut off lost its last part without an error, parts after the closing delimiter were read, a boundary inside a text ended the text, and a form with too many parts looked empty. Parts, header lines, fields and the whole form have limits. File names never have a directory or control characters. (#127, #163, #143, #145)
- **JSON bodies**: `Request.json_body` and `Kirin.json_body` accept JSON as RFC 8259 defines it, with at most 128 arrays and objects inside each other. `NaN`, `Infinity`, comments, invalid UTF-8 and numbers such as `1e400` are errors. Before, a `NaN` passed validation and made the answer a 500, and a deeply nested body took longer than its size explains. New `Kirin.Json`. GraphQL, MCP, tRPC, WebRTC signaling and JWT read JSON with it too. (#163, #141)
- **Schema**: replaces `Validation`. The time to read a value follows its size: before, a 632-byte body could keep a recursive `one_of` busy for minutes, and a list of wrong items cost quadratic time. A text matches a `pattern` or a `format` with all of it and not with one of its lines, so `^[a-z]+$` refuses a text with a line break. Numbers have to be finite, dates have to exist, and an unknown format does not compile. (#102, #113, #163, #139, #144)
- **Template**: `parse` reports a mistake with line, column and reason, and rendering takes a parsed template. Before, a section that was not closed with exactly `{{/if key}}` lost its condition and showed its content to everyone. (#164)
- **Template**: `interpolate` reads the text once and never looks into the values. Before, a value that held its own placeholder never returned and blocked the domain, and a value could print the value of another key. (#164)
- **I18n**: arguments of a translation are plain text. Before, a backslash in a value (a user name, a file path) raised an exception or changed the text, and one value could print another. (#164)
- **Db**: the log and the error messages have neither the parameters of a database address nor a part of its password. `connect` refuses an address in which a part of the password would be read as a host, a port or a path. Before, `safe_uri` kept `?password=...`. (#165)
- **Logger**: a message is one line, and nothing in it gives orders to a terminal, whatever a client has put there. Before, a line break in a text stayed one, so a client could write lines of its own into the log. (#179)
- **Request id**: `Request.id` comes from a random source, or from the field that `behind_proxies ~id` names. Before, the logger made it from the time in hundredths of a second, so requests of the same moment had the same. (#179)

### Fixed
- **GraphQL**: an operation is checked against the schema before anything runs: its fields, arguments, fragments and variables. Before, a mistake was found when the execution got there, and what stood before it had happened already: `mutation { transfer(amount: 5) nonsense }` had moved the money. (#199)
- **GraphQL**: an exception of a resolver is an error of its field, and the log has it with the name of the field. The other fields still have their values. Before, the whole request was a 500. (#199)
- **GraphQL**: after a field that failed and cannot be null, nothing more of a mutation runs. Before, all of it ran, and the client got one error and no word about what had been done. An item of a list that fails is `null` when it can be, and not the whole list. (#199)
- **GraphQL**: the server looks at `Accept`, and answers with the statuses and media types of "GraphQL over HTTP". Before, nobody could ask for `application/graphql-response+json`, and whatever was wrong had the status 400. (#199)
- **GraphQL**: the router knows the routes for GET and POST, and so do its 405, `OPTIONS` and the metrics. Before, `middleware` took these requests away in front of it. (#199)
- **Server**: what a handler raises is in the log with its backtrace in all `domains`, when the program has called `Printexc.record_backtrace true`. Before OCaml 5.5 a new domain does not record any because of that call, so the log had them for one domain only. (#197)
- **Server**: a stop that comes while the server looks up its address ends `run` as usual. Before, `run` raised `Invalid_argument`. (#183)
- **Redirects**: an address with spaces or with characters such as `가` is percent-encoded. Before, `redirect_local` sent the decoded path of a query as it was. (#184)
- **Solid**, **Svelte**: a page that redirects with 303, 307 or 308 does so. Before, the response had the status 200, and the browser stayed where it was. (#184)
- **Server**: the line with the address of the server goes to the log. Before, it went to standard output, where a program that talks MCP with the one that has started it may write nothing else. (#176)
- **GraphQL**: without introspection, `__typename` and a text such as `"__type"` are allowed, which clients like Apollo and Relay need. Before, every request that contained these letters got 403. (#174)
- **tRPC**: a GET for a procedure that does not exist gets 404 instead of 500. (#174)
- **GraphQL**: `variables` that are no object and an `operationName` that is no text are refused. Before, they were ignored, and a mutation ran without its arguments. A number that is too large and a text that does not end are errors of the document. Before, they raised an exception. (#174)
- **Request**: `is_json` compares the whole type in any case, and takes types that end in `+json`. Before, it was `true` for `application/jsonl` and `false` for `Application/JSON`. (#174)
- **ETag**: a 304 has the header fields of the page, such as `Cache-Control`, `Vary`, `Set-Cookie` and `Content-Security-Policy`, without those about its content. Before, it had the `ETag` only, and a browser kept the fields that a middleware further out had added for want of them. (#172)
- **CORS**: with a list of origins, every response has `Vary: Origin`. Before, only those to a page of the list had it, so a cache could give such a page a response that it may not read. An `OPTIONS` request that is not the question of a browser goes to the router. `~expose` names header fields that a page may read. (#172)
- **Password**: PBKDF2 follows RFC 8018, so other libraries get the same result, and `pbkdf2` returns keys of any length. New hashes are stored as PHC strings, `$pbkdf2-sha256$i=600000,l=32$salt$hash`. Hashes of earlier releases still verify, and `needs_rehash` is `true` for them. `verify` returns `Error` for a damaged hash instead of `false`. (#137, #162)
- **Session**: what a login stores is there in the next request. Before, a handler could not find the session that had just been made for a browser without one, so a first login was lost. (#168, #135)
- **Session**: somebody who follows a link from another site stays logged in: the cookie is `SameSite=Lax` instead of `Strict`. Several domains can use one store. The store in memory has a bound. (#168, #135)
- **Auth**: a role counts for every kind of login. Before, `require_role` refused everybody who had come with a session or an API key. A bearer token is read whatever the case of `Bearer`. (#168)
- **Cookie**: `get` and `get_all` read every `Cookie` header of a request. Before, they read the last one only. A response that sets or deletes the same cookie twice sends the last line only. (#162)
- **GraphQL**: an error reaches the client as an error. Before, a resolver error on a non-null field, and any validation error, was the whole response turned into a string inside `errors[0].message`. (#153)
- **Install**: `opam install kirin` failed: it asked for a package that no longer exists, and did not know where the libraries are that opam-repository does not have. The opam files say so now, and name every library that is used. (#81, #167, #193)
- **Tests**: the `with_eio` test helper sets the `Time_compat` clock, so the cache TTL, cache cleanup and metrics histogram tests pass. (#82)
- **Svelte, Solid**: data loaders receive the matched route parameters from `Request.params` instead of `[]`. The Solid `data_handler` and `data_routes` loaders take `params:Kirin.Request.params`. (#85)
- **I18n**: `set_fallback` raises `Invalid_argument` when the new link would close a fallback cycle, including `locale = fallback`. Before, looking up a missing key in a cycle never returned. (#106)
- **Template**: partial includes nest at most 32 deep and expand at most `max_partial_expansions` (100_000) times per render. An include past either limit renders as an empty string and logs one warning. Before, a cyclic `partials` resolver overflowed the stack. (#110)
- **Cache**: `create ~default_ttl`, `set ~ttl` and `get_or_set ~ttl` raise `Invalid_argument` for a NaN TTL. Before, such an entry never expired. (#117)
- **Cluster**: the supervisor waits `min_restart_interval` (default 1.0 s) before respawning a slot that crashed sooner than that. After `max_consecutive_crashes` (default 10) such crashes in a row, it stops the other workers and raises `Crash_loop`. A worker exits with status 0 when its entry point returns and 1 when it raises. (#119)
- **Health**: a check that raises reports `Unhealthy` and the other checks still run. The exception text is logged, not served. `ready_handler` returns 503 after `set_ready t false`. (#121)
- **WebRTC signaling**: what a browser sends reaches the other one. Before, `signaling_handler` answered the handshake and read nothing after it, so no two browsers ever found each other, and nobody left a room. (#138, #173)
- **Compress**: Accept-Encoding is read as RFC 9110 says: names in any case, weights, `*` and `x-gzip`. (#124)
- **Server**: `Kirin.run` and `Server.serve` set the `Time_compat` clock, as `Kirin.start` already did. (#129)
- **Pool**: a connection whose borrower raised or was cancelled is closed. Before, it went back to the pool, and the next borrower could read the answer to someone else's request. (#165)
- **Server**: when a handler answers without reading the request body, the server reads and drops the rest, so the next keep-alive request is parsed from the right bytes. If more is left than `limits.unread` allows, or it takes too long, the connection closes after the response. (#131, #159)
- **Server**: a body that a function makes is sent while it is made. Before, a stream stalled once 16 chunks were queued. The producer is cancelled when the client disconnects. New `Server.serve` serves on a socket the caller already listens on. (#146)
- **Pool**: `min_size` and `idle_timeout` work, and a closed pool lends nothing. Before, connections were opened and closed only when the program called `init` and `cleanup_idle`, and after `shutdown` the pool went on lending. (#165)
- **Db**: an exception or a cancellation inside `transaction` rolls the transaction back. Before, the connection went back to the pool with the transaction open, and what later callers wrote through it was reported as stored and then lost. (#165)
- **Db**: a request that is cancelled while it waits for a connection gives up its place. Before, it left the pool locked, and every later query waited forever. (#165)
- **Db**: a transaction returns an error when its connection breaks before the commit, or when a statement of it failed and the function ignored that. Before, both could be reported as stored although nothing was. (#165)
- **Db**: when the database ends a transaction because of an error, as SQLite does when the disk is full, the rest of the transaction gets an error. Before, those statements were stored without it. (#165)
- **Db**: `idle_timeout` and `connect_timeout` work, waiting for a connection and running a statement have a limit, and a connection that died with a restarted server is replaced before it is lent. (#165)
- **Db**: PostgreSQL connections are opened in a domain of their own. Before, opening one stopped every fiber of the caller's domain until the server answered. When a connection cannot be opened, every request that waits at that moment gets the error. (#165)
- **Db**: a request with `BEGIN`, `COMMIT` or `ROLLBACK` and a request with several statements return an error, and nothing is sent. Before, a connection could go back to the pool with a transaction that nobody ended, and SQLite could run one of several statements and report success. (#165)
- **Db**: one database can be used from several domains. Before, a statement from another domain ran and then raised, and its connection was lost to the pool. (#165)
- **Migrate**: a migration may have several statements. Before, with Caqti older than 2.3, SQLite ran only the second one, and the migration was recorded as applied. PostgreSQL ran all of them, but `up` returned an error and did not record the migration. (#165)
- **Migrate**: a migration and its record are one transaction. Before, a script that failed or a process that stopped halfway left changes that no record knew about, and the next `up` failed on them. (#165)
- **Migrate**: two processes that start together apply each migration once. Before, both ran the same scripts. (#165)
- **Migrate**: a script that changed after it was applied, an applied version that is not in the list and a version that appears twice are errors. Before, `up` reported success. (#165)
- **Fs_compat**: `save ~append:true` appends in a running server too. Before, it emptied the file first, and only the last text was left. (#165)
- **Server**: an exception raised by a route handler becomes a 500, whose text says nothing about it. The exception goes to the server log only. Before, the exception reached cohttp-eio, which wrote no response and dropped the connection. (#91, #169)

- **Response framing**: the server derives Content-Length, Transfer-Encoding and Connection from the body it sends, and drops the values that handlers and middlewares set. Before, a length set earlier was sent as it was: `Kirin.static` behind `Kirin.compress` announced the uncompressed length, and the client waited for bytes that never came. (#155)
- **Response framing**: a response to HEAD, a 204 and a 304 have no body bytes, and a 204 and a 304 have no `Content-Length: 0`. Before, a HEAD response carried the body, which the client took for the start of the next response. (#155)
- **Response framing**: an HTTP/1.0 client gets a streamed body that ends with the connection, not chunks it cannot decode. (#155)
- **Streaming**: when the code that produces a body raises, the connection closes without the last chunk, so the client sees a failed transfer. Before, a truncated body ended like a complete one. An HTTP/1.0 client can tell only when the length is known. (#155)
- **Streaming**: a producer waits until the client's connection took each chunk. Before, chunks were queued without a bound: a client that read nothing made the server buffer the whole body. (#155)
- **Streaming**: a producer is cancelled when the client closes the connection, also while it waits for its next chunk. Before, an event stream learned of it only when it wrote its next event. (#155)
- **Streaming**: when a `send` is cancelled halfway, by a timeout around it for example, the body has failed: later sends raise and the connection closes, so no other response can land inside the cut chunk. (#155)
- **Server**: a request without Content-Length and Transfer-Encoding has no body. Before, a DELETE, OPTIONS, POST, PUT or PATCH like that was answered after 30 seconds, and the next request on the connection was lost. (#155)
- **Server**: a request whose body may end elsewhere for another server is refused with 400: several lengths, a length next to chunks, malformed chunks. Before, the rest of such a body could be answered as a request of its own. (#155, #159)
- **Server**: a request body arrives as it was sent. With cohttp-eio, some bytes of a long body could be replaced by earlier ones, and a malformed chunk looked like the end of the body. (#159)
- **Server**: when the process has no file descriptor left for a new connection, the server logs it and tries again after a second. Before, it stopped. (#159)
- **Server**: a handler is cancelled when its client closes the connection. Before, only streamed responses were. (#159)
- **Server**: `Eio.Cancel.Cancelled` that a handler or a body writer gets from other work, such as a job that someone stopped, is an error of that request. Before, it stopped the server. (#155)
- **Server**: SIGTERM and SIGINT stop a server in steps: running requests get their responses, WebSockets and the streams of `Sse.follow` end, `run` returns, and the program cleans up. Each step has a limit. Before, the signal ended the process in the middle of its work. (#166)
- **Server**: `config.host` is the address that the server listens on, and may be a name or an IPv6 address. Before, it listened on every IPv4 address whatever `host` said. (#166)
- **Server**: a port that is taken is an error, `Cannot_listen`, whose text has the address and the reason. Before, a second server started on the same port, and each got some of the clients. (#166)
- **Server**: `run` starts the log writer, as `start` does. Before, writing a log line under `run` held up every other request. (#166)
- **Server**: when the server is cancelled in the middle of a response to an HTTP/1.0 client, the connection is reset. Before, the part looked like a whole response. (#166)
- **Router**: the most specific route is taken, whatever the order of the list, and two routes for the same requests are an error when the router is made. Before, the first route that fitted was taken: `/users/:id` before `/users/new` got `new` as an id. (#169)
- **Router**: patterns are compared with the decoded path, and `param` is decoded. Before, `/users/%ED%95%9C` had the parameter `%ED%95%9C`. (#169)
- **Router**: a method that a path does not have is answered with 405 and `Allow`, HEAD goes to the handler for GET, OPTIONS gets a 204, and a path that differs in the slash at its end a 308. Before, all of them were 404. (#169)
- **Router**: a path below the prefix of a `scope` goes through the middlewares of the scope, also when it has no route, or when only a route outside fits, such as `/*`. Before, the first was a 404 and the second went to the route outside, both past the middlewares, so anybody could find out which pages there are behind a login. (#169)
- **Router**: a `scope` applies its middlewares once. Before, it did that for each of its routes, so a middleware that keeps something between requests, such as a limiter, counted for each route alone. (#169)
- **Logger**: a server does not wait for the one who reads its log, with `run` as well as with `start`. Threads write the lines, 8 MiB can wait for each channel, and what does not fit is counted. Before, the server stopped answering when nobody read its standard error. (#179)
- **Cluster**: neither SIGTERM nor the restart of a worker waits for the one who reads the log. Before, the supervisor wrote about both first, so a pipe that nobody read kept the workers running. (#179)
- **gRPC**: `logging_interceptor` writes one line about each unary call to the log, when it is over, also when it fails. Before, it printed to standard output, and about a call that failed only that it had begun. (#179)
- **gRPC**: `logging_interceptor` and `timing_interceptor` measure with a clock that nobody sets. Before, a call had taken hours, or less than nothing, when the time of the computer was corrected meanwhile. (#204)
- **Metrics**: metrics can be made before the server starts, and in any domain. Before, the example of the documentation ended the program with `Effect.Unhandled`. (#179)
- **Metrics**: requests are counted by the server, when they are over: also those that ended with an exception, took too long or lost their client, and a stream with all of its time. Before, a middleware counted, which saw none of these, and `http_requests_in_flight` grew by one for each of them. (#169, #179)
- **Metrics**: requests are split by their route and not by their path. Before, everybody could make a new series for each request, with any path. (#179)
- **Metrics**: numbers have all their digits. Before, a counter of 1,234,567 was exported as `1.23457e+06`. Help texts are escaped, names are checked, a name that is taken is an error, and the order of labels makes no difference. (#179)
- **Trace**: spans inside of a request are exported. Before, only that of the request was. (#179)
- **Trace**: `traceparent` and `tracestate` are read as the W3C says. Before, ids of zeros were taken, a header of a later version was refused, `tracestate` was not passed on, and a trace that its sender did not want to keep was kept here. (#179)
- **Trace**: the exporter writes valid JSON. Before, a quote in an error message made the line useless, and most exceptions have one. (#179)
- **Trace**: the workers of a cluster make different ids. Before, the first request of every worker had the same. (#179)
- **Middleware**: the response to an exception, to a handler that takes too long and to a body that cannot be read goes through `cors` and `on_problem`. Before, the server answered outside of them: a 500 had no CORS headers, so a page from another site could not even see that it was a 500. (#169)
- **Cluster**: SIGTERM and SIGINT stop the workers as well, and those that do not end in time are killed. Before, only the first process ended, and the workers went on and kept the port. While one worker waits for its next start, the others are looked after. (#166)
- **Health**: the checks run at the same time, and one that has no answer within half a second is `Unhealthy`, whether it can be cancelled or not. Before, one database that did not answer kept every probe waiting. (#166)
- **Response**: `stream_flow`, which was `Stream.flow_response`, runs its writer. Before, it sent an empty body. (#155)
- **Files**: `Kirin.file`, which was `Kirin.stream_file_inline`, sends Content-Length, and answers 404 when there is no regular file at the path. Before, a missing file was a 200 with a cut body. (#155)
- **Files**: a download can go on where it broke off, and a video can be moved forward: a request for a part of a file gets a 206 with that part. Before, it got the whole file again. (#170)
- **Files**: `Kirin.attachment` gives a download a name in any language (RFC 6266, RFC 8187). Before, `stream_file` put the bytes of the name into the header as they were, which some browsers garble. (#170)
- **Static**: only GET and HEAD get a file, `/docs/` is `docs/index.html`, and the path of a directory leads there. Before, a POST got the file too, and a directory was a 404. (#170)
- **Media types**: `Static` and downloads use one table. Before, each had its own, and they disagreed: a static `.woff` was `font/woff2`, and a static `.mjs` was `application/octet-stream`, which browsers refuse to run. (#170)
- **ETag**: a 304 is an answer to GET and HEAD only. Before, a POST that had created something could end as a 304. `If-None-Match: *` and tags with a comma in them count, and a response that has an ETag does not get a second one. (#170)
- **Compress**: the ETag of a compressed page ends in `-gzip`, and the plain page has `Vary: Accept-Encoding` too. Before, both forms had the same strong ETag, so a cache could join parts of both, and a CDN that had seen the plain page first gave it to everybody. There are parts of the plain page only: a client that has the beginning of a compressed one, and says so with `If-Range` or `If-Match`, gets all of it. (#170, #190)
- **Compress**: a body that has a Content-Encoding and a response with `no-transform` stay as they are, and SVG is compressed. Before, the first two were compressed and SVG was not. A digest of the plain bytes (RFC 9530, or the older `Digest` and `Content-MD5`) is not sent with the compressed ones. (#170, #190)
- **Compress**: a body of more than 64 KiB is compressed in steps, and other requests go on in between, or on another domain with `~pool`. When the client leaves, the rest is left out. Before, it held up its domain until it was done. (#170, #190)
- **Cache**: `get_or_set` runs its function once for all callers that need the key at the same time, on every domain. When the request of the one that runs it ends early, another one takes over. Before, each caller ran it: when a popular entry expired, every request asked the database. (#170)
- **Cache**: every call but `remove_if` takes constant time. Before, a full cache looked at all of its entries for each new key. (#170)
- **Cache**: the function given to `remove_if` may use the cache. Before, a function given to `iter` or `fold` that did so blocked the cache for good. (#170)
- **Cache**: the age of an entry does not depend on the time of day, and a cache works before the server starts. (#170)
- **Fs_compat**: reading and writing a file holds up nobody, wherever an event loop runs. Before, a program without a server, and one that serves with `Server.serve`, held up all of its fibers unless it called `set_fs`. On macOS a slow disk held up a server too. When a disk hangs, no more than 64 calls wait for it in a thread each, and the next ones wait in line until the time of their request is over. (#190)
- **Files**: a file that is read while it is sent holds up nobody either. It is opened, read and closed in threads, so a client that leaves a download from a disk that hangs does not stop the server. When its first 64 KiB are not there before the time of the handler is over, the client gets a 504, unless the head has left already: with HTTP/2 it does when the response has to wait for its turn. (#190)
- **Fs_compat**: a file that cannot be read raises `Sys_error` with the path and the reason, in a server as in a test. Before, a server raised `Eio.Io`, which callers did not expect: a page without its Vite manifest was a 500 in the server only. (#170)
- **Fs_compat**: `save` puts a whole new file in the place of the old one. Before, it emptied the old one first: who read it at that moment got a part, and when the disk was full or the request ended, the old text was gone. Without Eio there was not even an error. (#170)
- **Fs_compat**: `load` in a server reads files that have no size, such as the ones in `/proc`. Before, they were empty. (#170)
- **SSE**: a client that has left, or that reads too slowly, holds nobody up. Before, it stayed in the `Broadcaster`, and when its queue was full, `broadcast` waited for ever. (#147, #161)
- **SSE**: a quiet stream sends a line every 15 seconds, and ends when the server stops. Before, a client that was gone was never noticed on a quiet stream. (#161)
- **MCP**: `GET` answers 405, as the protocol asks of a server that sends nothing on its own. Before, it opened an event stream on which nothing ever came. (#161)
- **Vue**: `Handler.auth_middleware` takes a `request_info`, so it can be used in `with_middleware`. `Handler.handle_streaming` sends one Content-Type. (#155)
- **tRPC**: a query sent by GET gets its `input`; before, it always got `null`. Input that is not JSON and a batch that is too long are answered with 400 instead of 500. (#163)
- **MCP**: a body that is not JSON is answered with 400 instead of 200, and an error has the id of its request. Before, the id was `null` when a tool failed or a parameter was wrong, so the client went on waiting. (#163, #167)
- **MCP**: a call may take as long as it needs. After 15 seconds, and as soon as the tool reports progress, the answer is an event stream. When the client leaves or cancels the call, the tool is cancelled. Before, a call was cut with a 504 after 30 seconds, and a cancellation changed nothing. (#167)
- **MCP**: the server for stdio goes on after a line that is no message and after a tool that raises, and works on several requests at the same time. Before, both ended the program. (#167)
- **Time_compat**: `sleep` suspends only the fiber when no clock is set. Before, it stopped the whole domain. It needs the event loop of Eio now; outside of it, `Unix.sleepf` is what waits. (#167)
- **Forms**: `Request.form_body` and `Kirin.form_body` read a form as the URL standard says: pairs in order, no split at commas, a repeated name once per value, at most 1000 fields. Before, a comment `hello, world` was read as `hello` with the pattern that the docs showed. (#163)
- **Request**: `query_all` returns every value of a repeated name, and `query` and `query_all` read the query string as `query_fields` does. Before, `query_all "tag"` on `?tag=a,b&tag=c` returned `a` and `b`. (#163)
- **Schema**: `min_length` and `max_length` count characters, not bytes: before, a Korean name of four syllables was longer than 10. `multiple_of` works for steps such as `0.01`, which refused almost every amount. A UUID may be in upper case. Whole numbers are compared exactly. (#163)
- **Multipart**: a file name may contain `;` and quotation marks, `filename*` is read (RFC 8187), the names of parameters ignore case, and a file input that was left empty is not a file. Before, `a;b.txt` became `"a`. (#143, #163)
- **Template**: `{{else}}` and end tags belong to the innermost open section, and `{{else}}` works in `unless` and `each`. Before, an `if` in an `if` printed parts of the wrong branch, and `{{#if user}}` around `{{#if user_admin}}` was never closed. (#164)
- **Template**: inside `each`, a name that the item does not have is looked up outside of it, and `{{this.name}}` works. Before, it printed nothing. (#164)
- **Template**: spaces inside the braces mean the same in every tag, the key in an end tag can be left out (`{{/if}}`), and a comment can hold a single `}`. A no-break space or another invisible character in a tag, copied from a web page, is an error; it used to be a part of the name, which then had no value. (#164)
- **Template**: `{{!-- ... --}}` is a comment that can hold tags, and `{{! ... }}` with a tag in it is an error. Before, both ended with the first tag in them, and the rest was on the page. (#164)
- **Template**: a byte order mark at the start of a template or a partial is dropped. Before, it was printed, and a browser that finds one in `<head>` moves the rest of the head into the body. (#164)
- **Template**: numbers print as in JSON: `10`, not `10.`, and large amounts with all digits. `0.0` counts as false, like `0`. (#164)
- **Template**: `each` walks the list once. Before, it counted the list twice for every row. (#164)
- **I18n**: the locale of a request is an argument of `translate` and `translator`, and a catalogue does not change after it is built. Before, `set_locale_from_header` wrote the locale into the catalogue that all requests share, so a request could be answered in the language of another. (#164)
- **I18n**: plural rules are those of CLDR 48, for all 217 languages that `Intl.PluralRules` knows, and checked against it. Before, 97 of these languages had a wrong form for some number up to 1000: Polish for 730 numbers, Croatian for 359 and Czech for 267; Hebrew had no form for 2, and Hindi and Portuguese used the plural for 0. A language without a rule is an error; it used to get the English rule. (#164)
- **I18n**: `load_json` and `load_directory` return a `Result`, and an error names the file and the key. Nested objects become dotted keys, and objects such as `{"one": ..., "other": ...}` become plural forms. A directory without a translation file is an error, and so is a file name that is no language, such as `common.json`. A byte order mark at the start of a file is dropped. Before, everything that was not a string was left out without a word, so there was no way to load plural forms. (#164)
- **I18n**: a text with a `{{` that is not closed, as in `Hello {{name}`, or with a no-break space between the braces, is refused when it is added or loaded, with its key. Before, visitors saw the braces. (#164)
- **I18n**: `detect_locale` follows the lookup of RFC 4647 and compares whole parts of a language tag. Before, it compared two letters, so `zh-TW` got `zh-CN` and Konkani (`kok`) got Korean. `ko;q=0` refuses Korean; it used to ask for it. A malformed weight used to count as 1. (#164)
- **I18n**: `detect_locale` knows the script that is usual in a region, from CLDR 48, for 32 languages that are written in several: `zh-TW` and `zh-HK` find `zh-Hant`, and `sr-ME` finds `sr-Latn`. (#164)
- **I18n**: `format_number`, `format_currency` and `format_date` follow CLDR 48 for 18 languages, checked against `Intl`; other locales get a neutral form with an ISO 8601 date, and so does `en` without a region. Every currency has its number of digits after the point. Before, `-123` was `-,123`, `1e15` was `1e,+15`, `$5` had no cents, Japanese and Chinese dates were written in Korean, and `en-GB` got the month first. (#164)
- **I18n**: the plural form follows the language of the text that was found, and `~count` fills `{{count}}` in texts without plural forms too. (#164)
- **Template**: `render`, `html` and the `Kirin.template_*` functions take a `Yojson.Safe.t`, the type they name as their context. Before, a value of that type did not compile. (#164)

### Added
- **GraphQL**: subscriptions. The client gets server-sent events, as the client library graphql-sse expects them. The resolver sends one value after the other, for example from a `Hub`, and is cancelled when the client leaves. Before, every subscription was refused. (#199)
- **GraphQL**: an error of a resolver can have a code for programs and more values, which the client finds in `extensions`: `error ~code:"NOT_FOUND" "There is no such post"`. (#199)
- **GraphQL**: `info.wants [ "author"; "name" ]` says whether the client asks for these fields below, so a resolver can load everything with one query. (#199)
- **Request**: `Request.preferred` chooses among media types what the client wants most, by its header `Accept`. (#199)
- **Compress**, **Static**: `~codings:[ zstd 19; Compress.gzip ]` compresses with other codings than gzip too. `Compress.coding` makes one of its name and a function, so an application can use the library that it has. A client gets the one that it likes best, and each form has a tag of its own. `Compress.accepted` and `Compress.encode` do the same for a text that an application keeps. (#190)
- **Owner**: a program can leave its tables in one domain, without locks, while the server runs in others. `Kirin.Owner.run` calls a function where the tables are, and `Kirin.Owner.handler` does so with whole handlers. Time limits, the log and the traces go along. (#189)
- **Metrics**: `kirin_unsent_responses` and `kirin_unsent_response_bytes` say how much waits for clients, and `kirin_requests_refused_total` how many requests got a 503 because the server had too much to do. (#188)
- **Rate limit**: `Ratelimit.daily ~requests:40 ~at:(0, 0) ~utc_offset:9.` allows so many a day, and all of them come back at that time. (#187)
- **Settings**: `Settings.from_environment` reads the settings of a program with a `Schema`, and ends it with a list of all that is missing or wrong. (#187)
- **XML**: `Kirin.Xml` writes a map of the site or a feed. Whatever is in a title, the document can be read. (#187)
- **HTTPS**: `Kirin.start` and `Kirin.run` take `~tls`, which `Kirin_tls.server` makes of a certificate. A certificate that was renewed needs no restart, and one that is over is an error in the log. `Kirin.moved_to` sends who comes without HTTPS to the right place. (#183)
- **HTTP/2**: a server with TLS speaks HTTP/2 with clients that can, and with ``http2 = `Always`` also without TLS, for a proxy. The log and the traces have the protocol of each request. (#183)
- **Responses**: `Kirin.data ~content_type bytes` for pictures, XML, calendars and everything else without a function of its own. (#184)
- **Server**: writes one line about each request when it is over: what was asked for, the status, the time, the size, who has asked, and how it ended. Requests that no handler has seen, streams and WebSockets have one too. `config.on_finished` gets the same as a value, `Kirin.Finished.t`. (#179)
- **Request id**: every response has an `X-Request-Id`, and every line that is written while the request is served has it as well: in a view, in the function of a stream, in the background. (#179)
- **Logger**: `configure ~errors` is a second place for warnings and errors, `redirect` gives all entries to another logger, `~backtrace` says where an exception has come from, and libraries that write with `Logs` come out in the same log. (#179)
- **Metrics**: a server with `metrics` in its config counts its requests, connections, WebSockets, event streams, background work and lost lines, and tells memory, CPU time and descriptors of the process. The names are those of OpenTelemetry where it has one. `gauge_of` and `counter_of` read a number that somebody has already. (#179)
- **Trace**: a server with a `tracer` in its config makes a span for each request, and `Trace.span name fn` one for a part of it, which finds by itself what it belongs to. The lines of the log have the ids. Spans are exported in batches, and no request waits for that. `Trace.otlp` makes what a collector of OpenTelemetry takes, and `create ~sample` keeps a part of the traces. (#179)
- **Health**: `create ~build` says which version of the program runs, and `Metrics.info` says it in the metrics. (#179)
- **Middleware**: `Kirin.provide` keeps a value of the request, such as its language, where every view finds it. (#179)
- **Schedule**: `Kirin.Schedule` runs a function every so many seconds, or once a day. No run begins before the last one has ended, and each has a time limit. After a failure it tries again in a minute, then after twice as long each time, up to an hour. When the server stops, what runs has the time that a request has. (#178)
- **HTTP client**: new package `kirin-client` asks other servers over HTTP/1.1, with TLS for `https`. Every wait has a limit, connections stay open for the next request, and an error says whether the server may have got the request. Further tries, with growing pauses and `Retry-After`, and redirects are there for programs that ask for them. `with_response` gives a body to a function while it arrives, and `Events` reads event streams, as language models send them. A program that opens the URLs of its users can refuse addresses inside its own network. At most 64 names of servers are looked up at the same time, and each once for all requests that want it, so a name server that does not answer cannot take all threads. `examples/http_client` is a server that uses it, and `docs/API.md` has the functions with which a login (`Oauth2`) and an exporter of spans do. (#181, #203)
- **HTTP client**: `with_cookies` makes a client that keeps cookies as a browser does, for one user of other servers. After a redirect from one site to another it sends those that a browser sends there, as their `SameSite` says. `keep_cookies` gives it the cookies of a response that came another way. (#186)
- **HTTP client**: `create ~random` is where the pauses before another try get their part by chance. (#186)
- **Server**: `Server.serve ~leaving` is told that the server will stop soon, as `run` is by a signal when its config has a `notice`. `Server.check` raises for a config with which `run` would not start. (#186)
- **Time_compat**: `restoring_clock` runs a function, and puts the clock back that was there before. (#186)
- **Testing**: new package `kirin-testing` for the tests of applications. Handlers are servers on a network in memory, and `kirin-client` asks them, so a test sees what a user gets, with limits, compression, cookies, streams and WebSockets. The clock goes on when everybody waits: a test of a time limit takes no time, and one that waits for something that never comes fails. A test can also write byte by byte: as a client that is slow or leaves in the middle, and as a server whose answer is cut, is no HTTP, or never comes. What a browser would not do does not pass here either: a cookie with `SameSite=Strict` does not come along from another site, and a WebSocket does not open when the server speaks none of the subprotocols of the page. (#186)
- **Example of an application**: `examples/board` has the tasks of a team in a database, with pages for people, an API for programs and tools for language models. What one of them changes, the others see at once. Its tests run on a network in memory. (#201)
- **HTTP**: `kirin.http` reads what a client gets: the head of a response (`Response_head`), a body that goes on until the connection ends (`Body.until_end`), and dates in their three formats (`Date.parse`). (#181)
- **TLS**: new package `kirin-tls`. `Flow` is a connection with TLS 1.2 or 1.3 for servers and for clients, on top of `ocaml-tls`. Several fibers may write while another one reads, a read or a write that is cancelled does no harm, and a connection that was cut is told apart from one that has ended. `Certificate` reads a chain and a key from files, takes new ones while the server runs, and makes certificates for development. The cipher that costs the processor the least comes first, and there is no key exchange with finite fields. (#177)
- **WebRTC signaling**: `Kirin.Signaling.join` brings a browser into a room, where it learns who else is there and can send to each of them. The application chooses the path, who may come, and what the others see of somebody. `examples/webrtc_chat` is a chat over data channels. (#173)
- **Schema**: `Schema.Error.summary` is one line about a list of errors. (#173)
- **HTML**: `Kirin.Html` has a function for each element and attribute of the HTML standard. What they make has a type of its own, so the compiler finds a text that nobody has escaped. An address with a script leads nowhere, and `json_script` has data that cannot end it. `Kirin.page` and `Kirin.fragment` make a response of it. (#185)
- **Addresses**: `Kirin.Url.path` makes an address of this site from parts that may contain anything, and `Url.ascii` writes a whole address for a header field. (#185)
- **JSON**: `Json.for_script` writes a value for the inside of a script, and `Json.for_header` one for a header field. `Kirin.json` writes `<`, `>` and `&` as escapes too, so nobody can take a text in it for HTML. (#185)
- **htmx**: `Kirin_htmx.respond` answers one address with a page, or with a part of it for htmx, and keeps the part out of the caches of a CDN. `config` makes htmx show a form with its mistakes. `Response.trigger` sends events with typed details, `Request` reads names and texts in every language. `examples/shopping_list` works with htmx and without JavaScript. (#185)
- **Security headers**: `Kirin.security_headers` tells browsers not to guess types and not to show a page in a frame of another site, for all responses, also errors. It also sends a `Content-Security-Policy` and `Strict-Transport-Security`. (#172)
- **Proxies**: `Kirin.behind_proxies` takes the addresses of the proxies in front of the server. `Request.client`, `Request.scheme` and `Request.host` say who asks, whether over HTTPS, and for which site. The log has one warning when a proxy is not named. `Kirin.canonical` sends visitors of other hosts, and those without HTTPS, to one address. New `Kirin.Ip`. (#171)
- **Errors**: `Kirin.problem` says what is wrong, and `Kirin.on_problem` how errors look, for those of handlers and for those of Kirin. Without it, browsers get a small page and others JSON (RFC 9457). New `Kirin.Problem`. (#169)
- **Middleware**: `Kirin.on_response` changes every response, also the one to a failure. `Kirin.Server.answer` is what a client gets from a handler, for tests of what fails. (#169)
- **Router**: `Kirin.rest` is what the star at the end of a pattern stands for. `Kirin.through` puts middlewares around some routes without a prefix, `Kirin.time_limit` gives them another time limit, and `Request.route` is the pattern that was found, to count requests by. `router ~on_exception` answers for exceptions of the application. (#169)
- **HTTP**: new library `kirin.http`, which reads HTTP/1.1 requests from a connection: `Target`, `Head`, `Framing`, `Body`. It refuses what two servers could read differently, such as Content-Length next to Transfer-Encoding. (#157)
- **HTTP**: `kirin.http` serves connections: `Listener`, `Connection`, `Response`, `Limits`. Every wait for a client has a limit. What a handler sends goes to the client from its own fiber, so nothing queues for a client that reads slowly. A client that leaves cancels its request. When the process has no descriptor left for a new connection, the listener waits and tries again. A 101 response gets the connection. (#158)
- **HTTP**: the writer of a streamed response can use `Application.time.inside` for what it does before its first bytes, and raise `Application.Too_slow` for a 504. Kirin does so for files. (#190)
- **Schema**: one typed declaration reads JSON, a form with or without files, or a query string into an OCaml value and returns all errors with their paths and a closed variant of codes. It has optional fields, lists, unions with and without a tag, recursive schemas, own checks with `map`, and it writes itself down as JSON Schema 2020-12. `Kirin.Input` reads requests with it; `Kirin.validated_query` and `Kirin.validated_form` join `Kirin.validated`. (#163)
- **API**: `Kirin.Api` makes routes that say what they read and what they answer. The same declaration reads the request, all of its parts, and makes the OpenAPI 3.1 document, so the document asks for what the server accepts. Such routes go into the router, a `scope` and `through` like all others. `Api.differs` compares the answers of a test with what was declared. A mistake in a declaration stops the program when it starts. (#191)
- **Schema**: `named` gives a schema a name, under which a document has it once. A text of a form is also read from a `Blob` with the type `text/plain`. (#191)
- **Auth**: `Auth.input` is the principal as an input of a route of `Kirin.Api`, and the document says how a client logs in. `Auth.make` takes `~credentials` for that. (#191)
- **Cookie**: `Cookie.name`. **Media_type**: `Media_type.is_valid`. **HTTP**: `Kirin_http.Response.status_has_content`. (#191)
- **Forms**: `Kirin.Urlencoded.parse` reads the fields of a form as a list, `Kirin.Urlencoded.fields` as a sequence. `Request.query_fields` returns every parameter of the query string in order. (#163)
- **Multipart**: `Multipart.iter` gives each part to a function while it arrives, so an uploaded file need not fit into memory. (#163)
- **MCP**: the new `Kirin_mcp` serves the revisions 2026-07-28, 2025-11-25 and 2025-06-18 of the protocol. Tools have typed input, know who is calling, report progress, and answer with text, pictures, sound, resources or JSON of a declared shape. There are resources at templates of addresses, completion for prompts, and the metadata with which clients find the authorization server (RFC 9728). It keeps nothing from one request to the next, so it can run behind a load balancer. CI runs the conformance suite of the protocol. (#167)
- **MCP**: `Mcp.server_for` chooses a server for each request, by who is calling, and so tools can come and go while the program runs. `Mcp.json_tool` takes the JSON Schema that an application has already. `~on_finished` hears of every call when it is over, and how it has ended. (#167)
- **Schema**: `field` and `optional_field` take a `~description`, which is a part of the JSON Schema. (#167)
- **Request**: `Request.fork` runs a function that goes on when the handler has returned, until the response has been sent or the client has left. (#167)
- **Origin**: `Kirin.Origin` reads the header with which a browser says whose page sends a request. (#167)
- **Response**: `Response.stream` takes `?length`, sent as Content-Length. A body that turns out longer or shorter closes the connection. New `Response.body_to_string`. (#155)
- **Server**: `Kirin.Limits` has a limit for every wait for a client, and for every size a client decides: idle connections, the head and the body of a request, a response the client does not take, the number of connections. A route can set its own with `Request.set_time_limit` and `Request.set_body_limit`. (#155, #159)
- **Server**: `run` and `serve` take `?stop`, a promise that ends the server after the running requests. (#159)
- **Server**: `start` and `run` take the same settings: `host`, `port` (0 for a free one), `~on_ready`, `domains`, and the times for stopping. `Server.stop_on_signal` tells a signal to the rest of the program. (#166)
- **Request**: `background` runs a function that goes on after the response, and that a stopping server waits for. `stopping` and `server_is_leaving` tell a handler that the server stops. (#166)
- **Health**: `/ready` answers 503 from the moment when the server was told to stop. (#166)
- **Request**: `Request.make` builds a request for a test from a method, a target, headers and a body. New `target` and `with_meth`. (#159)
- **WebSocket**: `Websocket.upgrade` serves a connection: a function receives and sends whole messages, and Kirin answers pings, sends its own, bounds what waits, and closes with a code. (#160)
- **Hub**: passes messages on to every subscriber, in any domain. `publish` never waits. A subscriber that is too slow, or comes back too late, is told how many messages it has missed. (#161)
- **SSE**: `Sse.follow` sends what is published in a hub. A new client gets a snapshot first, one that comes back goes on where it was, and one that has missed too much gets the snapshot again. `Sse.stream` is for a response with an end. (#161)
- **Response**: the function of a `Stream` body learns when the server wants to stop. (#161)
- **Response**: `Response.upgrade` answers with a 101 and hands the connection to a function. (#159)
- **Static**: `Static.load` reads a directory when the program starts, and `Static.url` gives a file a URL with its hash, which browsers keep for a year without asking. Files have ETags, ranges and a gzip form that is made once. With `~for_one_user:true` no CDN keeps them. When a file on the disk has changed since then, its requests fail, and a response that has begun is cut. `Static.live` looks at the disk for each request, for development and uploads. `Kirin.file` is a handler for one file. (#170, #190)
- **Static**: `Static.page` answers all paths of an application in one page with its `index.html`. `Static.urls` lists the URLs with a hash, and `Static.version` is one text for all of them. (#170)
- **Conditional**: `Conditional.respond` looks at `If-Match`, `If-None-Match`, `If-Range` and `Range` before a handler makes its response, so a 304 costs no work and a lost update is a 412. `Kirin.etag` does the same for responses that are ready. `Etag.weak` makes the tag of a page from everything that the page depends on. (#170)
- **Cache**: `get_or_set_result` keeps an `Ok` and no `Error`, so a database that is away for a second is not away for as long as an entry lives. (#170)
- **Cache-Control**: `Kirin.cache_control` gives a group of routes a policy, which is a value and not a text. For a response that sets a cookie a public policy becomes a private one, and an error gets `no-store`. (#170)
- **Media_type**: the table of media types, which an application can extend. (#170)
- **Db**: `transaction ~isolation`, `stats`, `public_message` for responses, `statement_timeout`, `max_age`, and `prepared_statements = false` for proxies such as PgBouncer. An error about a missing driver names the package to add. (#165)
- **PostgreSQL**: new package `kirin-postgresql`, which brings the driver. `Kirin_postgresql.sqlstate` is the code of an error, by which an app recognises a transaction that has to run again. (#165)
- **Migrate**: `without_transaction` for statements such as `CREATE INDEX CONCURRENTLY`, and `mark_applied` for a database that has its tables already. `down` takes `Last n`, `Down_to version` or `All`. (#165)
- **Session**: the data are a value of a type of your own, read with a `Schema`. `Session.update` loses no change when two requests, domains or processes change one session at the same time, and gives the handler what the change took out, such as a message for the next page. `Session_store.memory` and `Kirin_db.Session_store`, for PostgreSQL and SQLite, keep them. (#168)
- **Auth**: `Auth.require check handler` gives the handler the one who sent the request, as a value of a type of your own. `Session.check`, `Auth.bearer` and `Auth.api_key` are checks; `Auth.first`, `only` and `and_then` combine them. `Auth.run` is for code that writes its own answers. (#168)
- **OAuth2**: `Oauth2.finish` exchanges the code and finds out who the user is, and `refresh` gets new tokens. `openid` is for any provider of OpenID Connect, and `custom` for those with OAuth 2.0 alone. The HTTP client is a function that you pass. (#168)
- **JWT**: RS256 and ES256 with the keys of a JWKS. (#168)
- **Signed**: `Kirin.Signed` signs a value for a link in a mail, for one purpose and for a time. `Kirin.Secret.equal` compares secrets in constant time. (#168)
- **Response**: `redirect_local` leads to an address from the request only if it is a path of this site. `Urlencoded.encode` writes a query. (#168)

### Changed
- **Server**: a response takes a buffer of 4, 16 or 64 KiB, as much as it needs, instead of always 64 KiB, and more of them are used again. New ones made the garbage collector work more often. On a virtual machine with four cores and OCaml 5.5, a short response to one of 64 clients costs 14 µs of CPU instead of 18, and to one of 900 clients 27 instead of 54. (#200)
- **Log**: after each write the log rests for 5 ms, and then writes all lines at once that have come meanwhile. A thread that had to wake up for each line cost more than the request. With a line for each request, the measurement above says 21 µs instead of 32. (#200)
- **Packages**: `opam install kirin` brings what a server needs, and no longer Caqti, GraphQL, gRPC, WebRTC and TLS. `kirin-tls`, `kirin-client`, `kirin-testing`, `kirin-oauth`, `kirin-db`, `kirin-postgresql`, `kirin-graphql`, `kirin-grpc`, `kirin-webrtc` and `kirin-browser` are packages of their own. Their modules have the same names with an underscore, such as `Kirin_db` for `Kirin.Db`. (#68, #193)
- **Removed**: `Grpc.start_unified`, which started the gRPC server and nothing for the HTTP handler that it took. `docs/API.md` shows a program with both. (#193)
- **OpenAPI**: `Kirin.Openapi` is gone, and `Kirin.Api` takes its place. The old module wrote a document from a second description of the routes, which could say something else than the routes did. It left out some of what it was given, such as who may call the API, and wrote documents that were not valid, such as one with the same path twice. Its pages for Swagger UI and Redoc did not escape their title, and ran whatever version of a script a CDN had. The reference has a recipe for such a page. (#191)
- **Removed**: `Kirin.Tls_config`, `tls_config`, `tls_from_pem`, `tls_dev`, `tls_validate` and `tls_error_string`. No server took what they returned. (#183)
- **Responses**: `set_header` puts a header in the place of the one before, and `add_header` adds one more. `with_header` did the second and read like the first, so a page could have two `Content-Type`s. It is gone, like the other second names in `Kirin`. (#184)
- **Redirects**: `redirect` sends 303 instead of 302, so a browser gets the next page with GET also after a PUT or a DELETE. It takes the five statuses of a redirect only. (#184)
- **Logger**: a terminal gets text; everything else gets JSON, as before. `Fatal`, `emit`, `shutdown`, `config` and `~trace_id` are gone. (#179)
- **Time_compat**: `timed` and `timed_ms` are gone. They took the difference of two times of the day, which is no duration when somebody sets the clock in between. `Mtime_clock.counter` measures how long something takes. (#204)
- **Metrics**: a label is a function from a value of the program to a text, and `counter`, `gauge` and `histogram` are functions of one module. `Summary`, `middleware`, `http_metrics` and the modules `Counter`, `Gauge` and `Histogram` are gone. (#179)
- **Trace**: a span is a function around the work. `middleware`, `start`, `finish`, `child_span` and the exporters are gone, and a response has no `traceparent`. (#179)
- **Removed**: `Kirin.Testing`, whose requests no handler could take, in favour of `kirin-testing`. (#186)
- **Removed**: `Kirin.logger` and `Kirin.timing`. The server writes the line itself, and the time is in the log, the metrics and the traces. (#179)
- **GraphQL**: `routes "/graphql" schema ~context` are the routes for the router, in place of `middleware`, `batched_handler` and `introspection_handler`. `~context` may return any type, so that resolvers can see the user. `~limits` says how large an operation may be, and how many requests may come in one array: without it none. (#174, #199)
- **GraphQL**: `kirin-graphql` runs operations itself. It reads them with `graphql_parser`, and does not need the library `graphql` any more. Types are written as before. (#199)
- **Removed**: the GraphQL Playground, whose project is archived, and which came from a CDN without a version or a hash. `docs/API.md` has a route that serves GraphiQL. The parts of `handler` that only tests used are gone too, such as `parse_request` and `error_response`. (#199)
- **WebRTC signaling**: `signaling_handler`, `stun_servers_handler`, `routes`, and the rooms and messages of `WebRTC.Signaling` are gone, for `Kirin.Signaling.join`. (#173)
- **CORS**: `` Kirin.cors (`Only [ "https://app.example.com" ])`` names the pages that may read responses. A page may use the methods and header fields that it asks for, so there are no lists of them. `Middleware.cors_config` and `default_cors_config` are gone. (#172)
- **Rate limit**: `rate_limit 300 ~per:60.` takes how many requests in how many seconds, and `Ratelimit.take` counts other things, such as the attempts to log in to one account. The records of settings, `get_client_id`, `check_rate_limit`, `Store` and `Storage` are gone. What is known about a client that has left is removed after twice the time of the limit; before, it stayed until the program called `Store.cleanup`. Of a key with more than 64 bytes, only the SHA-256 is kept. (#171)
- **WebSocket**: `` `Same_host`` compares with `Request.host`, and a port that is the usual one counts as none. (#171)
- **Server**: without a `host` a server listens on 127.0.0.1 and is reached from the same machine only. A container needs `~host:"0.0.0.0"`. (#166)
- **Server**: one domain runs the handlers unless `config.domains` says otherwise. Before, `start` took one for each core, and two handlers could change the same `ref` or `Hashtbl` at the same time. (#166)
- **Tests**: test code waits with `Eio.Time.sleep` instead of `Unix.sleepf`. (#83)
- **Tests**: property-based tests (qcheck) for `Cache` and `Pool`. The test build needs `qcheck-core` and `qcheck-alcotest` 0.21 or later. (#76)
- **Tests**: the test build needs `alcotest` 1.7.0 or later, for `Alcotest.skip`. (#162)
- **Pool**: the pool lives in a switch, opens and closes its connections by itself, and serves callers on every domain. `use` returns a `result` with a typed error. With `~domain_mgr` the connections are opened in a domain of the pool, for a C library that blocks. (#165)
- **Db**: `connect` takes the `env` of `Eio_main.run` as it is, and returns an abstract `Db.t` in place of Caqti's pool. Errors keep Caqti's cause, and a function given to `use` or `transaction` may return errors of its own. (#165)
- **Migrate**: `up`, `down` and `status` take a `Db.t` and no `~scheme`, and return a `result` with a typed error. `Newer_version` tells a server of the old release that a newer one has changed the database. (#165)
- **Response body**: `Response.Stream` holds a function that sends the body in direct style; `Response.Producer` is gone. (#155)
- **Static**: `Kirin.static` takes a value of `Static.load` or `Static.live` in place of a prefix and a directory. Scripts are `text/javascript`, as RFC 9239 says, and every file has `X-Content-Type-Options: nosniff`. (#170)
- **Etag**: `Etag.t` is private, `parse` returns an `option`, `strong` refuses a text that no tag can have, and `weak` takes a list of texts. (#170)
- **Removed**: the module `Stream` with `Kirin.stream_file`, `stream_file_inline`, `save_upload` and `read_chunks`. `Response` has streams, `Static` has files, and `Eio.Flow.copy` writes a request body to a file while it arrives; `save_upload` had all of it in memory. (#170)
- **Removed**: the coding `deflate`, which is two different formats on the wire (RFC 9110, 8.4.1.2); functions of `Cache`, `Compress`, `Etag` and `Fs_compat` that did nothing or were another one in a line. (#170)
- **Removed**: `Server.config.stream_read_timeout`, which nothing read; the helpers that framed chunks by hand in `Kirin_solid.Streaming` and `Kirin_vue.Streaming`. (#155)
- **Removed**: `Kirin.websocket`, `Websocket.middleware`, `Websocket.handler` and `ws_echo_handler`, which answered with a 101 and then left the connection to nobody (#159); the functions of `Websocket` for single frames and handshakes, `Kirin.ws_*`, `Kirin.is_websocket_upgrade` and `Kirin.websocket_upgrade` (#160).
- **Removed**: `Sse.Broadcaster`, `Sse.handler`, `Sse.response` and `Sse.response_legacy`, in favour of `Hub`, `Sse.follow` and `Sse.stream`; `Sse.middleware`, which did nothing; `Kirin.sse` and `Kirin.sse_*`, which are functions of `Kirin.Sse`. (#161)
- **MCP**: `kirin.mcp` is a library on top of `kirin`, and `Kirin.Mcp` is gone. (#167)
- **Removed**: the MCP client, which never sent a request over HTTP and lost messages over stdio; the tasks, the governance and the log messages of the MCP server, which changed nothing. (#167)
- **Removed**: `Fs_compat.set_fs`, which nobody needs any more: the functions work in a thread by themselves. (#190)
- **Removed**: `Db_events`. Its listener never connected to a database: it made up a notification every five seconds. (#165)
- **Removed**: `Kirin_auth.Csrf` and `Kirin_auth.Middleware`, in favour of `Cross_origin` and `Auth`; the parts of `Session`, `Jwt` and `Oauth2` that an application had to put together itself. (#168)
- **Dependencies**: `kirin-oauth` needs `mirage-crypto-pk` and `mirage-crypto-ec`, for RS256 and ES256. (#168)
- **Removed**: `Shutdown`, whose work the server does now; `Health.register`, `is_ready` and `ready_status`; `Cluster.spawn_worker`, `create_socket` and the types `t` and `worker`. (#166)
- **Removed**: `Jobs`, which lost its queue when the program ended and kept every result; `Parallel`, which stopped the other requests of its core; `Backpressure` and `Sync`. `docs/API.md` has the code for long computations, functions that block and other programs, with a limit for each. (#178)
- **Dependencies**: Kirin serves HTTP/1.1 with its own library `kirin.http`. `cohttp` and `cohttp-eio` are gone; `http` stays for methods, status codes and headers. (#159)
- **Dependencies**: `ws-direct-core` reads and writes WebSocket frames. (#160)
- **Dependencies**: `logs`, for the messages of libraries, and `yojson` >= 3.0, which has no values that are not JSON. (#179)
- **Dependencies**: `kirin-tls` needs `tls` >= 2.1.5, `x509` >= 1.2.0, `ptime`, `domain-name` and `ipaddr`. (#177)
- **Dependencies**: Kirin requires OCaml >= 5.2, and `kirin-db` needs `caqti` and `caqti-eio` >= 2.2.4 and < 3.0. CI builds on OCaml 5.2, 5.4 and 5.5. (#133, #165)
- **Tests**: the database tests run on SQLite, on PostgreSQL when `KIRIN_TEST_POSTGRES` holds the URI of a database they may write to, and through PgBouncer in transaction mode when `KIRIN_TEST_PGBOUNCER` holds the URI of the proxy, as in the Linux jobs of CI. The test build needs `caqti-driver-sqlite3`, `caqti-driver-postgresql` and `postgresql`. (#165)

## [2.1.0] - 2026-03-22

### Security
- **JWT**: Constant-time comparison for JWT signature verification (#51).
- **CORS**: Fixed empty origin omission; body size 413 response (#53).
- **Auth**: Replaced global ref with per-request Hmap context to fix auth race condition (#56).
- **Critical sweep**: 7 security and correctness fixes (#52).

### Fixed
- **Auth**: Resolved double-execution of auth middleware (#57).
- **GraphQL introspection**: Added introspection control toggle (#57).
- **Stream producer**: Fixed producer lifecycle for proper cleanup (#57).

### Changed
- **Stream I/O**: Converted blocking Unix I/O to Eio.Path operations (#55).
- **Version**: Bumped from 2.0.3 to 2.1.0.

## [2.0.0] - 2026-03-20

### Breaking Changes

See [BREAKING-CHANGES.md](./BREAKING-CHANGES.md) for migration guide.

- **WebRTC**: `PeerConnection` and `DataChannel` modules removed. Use `create_peer`, `create_datachannel`, and `Peer` instead.
- **WebRTC Type Rename**: `webrtc_ice_state` renamed to `webrtc_connection_state`.
- **Stream EOS**: `string Eio.Stream.t` changed to `string option Eio.Stream.t`. `None` signals end-of-stream.

### Added
- **Maturity Annotations**: All `.mli` files annotated with `@status stable`, `@status needs-work`, or `@status experimental`.
- **BREAKING-CHANGES.md**: Migration guide for v1.x to v2.0.0.

### Changed
- **Version**: Bumped from 1.4.0 to 2.0.0.

## [1.0.0] - Unreleased

### Changed
- **WebRTC**: Replaced internal mock PeerConnection/DataChannel with real ocaml-webrtc thin wrapper. Full ICE, DTLS, SCTP, and DataChannel stack via `Webrtc_eio`.
- **WebRTC API (breaking)**: `Kirin.WebRTC.PeerConnection` and `Kirin.WebRTC.DataChannel` modules removed. Use `Kirin.WebRTC.create_peer`, `Kirin.WebRTC.create_datachannel`, and `Kirin.WebRTC.Peer` instead.
- **WebRTC Config**: `webrtc_config.ml` now re-exports `Webrtc.Webrtc_eio.connection_state` (6 variants: New/Connecting/Connected/Disconnected/Failed/Closed) for type equality with peer-level state. Added `ice_server_of_stun`/`stun_of_ice_server` conversion functions.
- **WebRTC Type Rename (breaking)**: `Kirin.webrtc_ice_state` renamed to `Kirin.webrtc_connection_state`.
- **WebRTC ICE Role**: `create_peer` now maps `Client` to `Ice.Controlling` and `Server` to `Ice.Controlled`.

### Removed
- Internal mock PeerConnection and DataChannel (303 lines of mock code).
- Dead types: `datachannel_state`, `datachannel_options`, `default_datachannel_options` from `webrtc_config`.

## [0.9.0] - 2026-03-08

### Changed
- **Stream EOS Type Safety**: `string Eio.Stream.t` to `string option Eio.Stream.t` — `None` signals end-of-stream instead of empty string sentinel. Prevents false EOS on protocols where empty string is valid data.
- **Traceparent Hex Validation**: `parse_traceparent` now validates hex characters (lowercase a-f, 0-9) per W3C Trace Context spec.
- **Random Seeding**: `Random.self_init ()` at module init for trace ID uniqueness.
- **File Splits**: validation.ml, testing.ml, webrtc_adapter.ml, metrics.ml split into sub-modules via `include` pattern. Public API unchanged.
- **Coverage Gate**: CI threshold raised from 50% to 60%.

### Fixed
- **Stream Producer EOS Safety**: All 3 producer functions (`response`, `file_response`, `file_inline`) wrapped with `Fun.protect ~finally` to guarantee `None` (EOS) is always sent even on producer exception. Prevents consumer fiber hang.
- **WebRTC Signaling Exception**: Narrowed `decode_message` catch-all to `Yojson.Safe.Util.Type_error`.

### Added
- **.mli Interface Files**: Added for 8 more modules (trace, backpressure, cache, validation, metrics, websocket, sse, cookie). Total: 15.

## [0.8.0] - 2026-03-07

### Added
- **Trace Module**: Lightweight request tracing with W3C Trace Context (`traceparent`) support. Pluggable exporters (Stderr, JSON). No OpenTelemetry dependency.
- **Middleware Context**: `ctx : Hmap.t` field on `Request.t` for type-safe state sharing between middleware.
- **.mli Interface Files**: Added for 7 core modules (request, response, router, middleware, server, stream, pool).
- **CI Coverage**: `bisect_ppx` coverage job with 50% warning gate.

### Fixed
- **Streaming**: `Response.Producer` now uses true chunked streaming via `Eio.Flow.source` adapter instead of buffering the entire response in memory.
- **Exception Narrowing**: Narrowed 46 broad `with _ ->` handlers to specific exception types across 20+ files.

### Changed
- **OpenAPI Split**: `openapi.ml` (868 lines) split into `openapi_schema.ml` + `openapi_ui.ml`. Backward compatible via `include Openapi_schema`.

## [0.5.2] - 2026-02-04

### Fixed
- **Cache Module**: Replaced `Stdlib.Mutex` with `Eio.Mutex` to prevent fiber blocking during cache operations.
- **SSE Module**: Implemented real streaming via `Producer` pattern instead of buffering entire response. Added `response_legacy` for backward compatibility with list-based API.

### Changed
- **`Kirin.sse_response`**: Now points to `Sse.response_legacy` for backward compatibility.
- **`Kirin.sse_stream_response`**: New function for real-time SSE streaming from `Eio.Stream`.

## [0.5.1] - 2026-02-02

### Fixed
- **Time_compat**: Added Eio-native timestamps module.

## [0.5.0] - 2026-02-02

### Added
- **Fs_compat Module**: Eio-native file I/O with blocking fallback
  - `Fs_compat.set_fs` for global filesystem injection at startup
  - `Fs_compat.load` / `load_binary` for reading files
  - `Fs_compat.save` for writing files
  - `Fs_compat.file_exists` / `is_directory` / `readdir`
  - Prevents fiber blocking during file operations

### Changed
- **19 Modules Migrated**: All blocking file I/O converted to `Fs_compat`
  - Core: `i18n.ml`, `tls_config.ml`, `static.ml`, `testing.ml`
  - React: `manifest.ml`, `assets.ml`, `vite.ml`
  - Angular: `handler.ml`
  - Astro: `handler.ml`, `ssr.ml`
  - Preact: `manifest.ml`
  - Qwik: `handler.ml`, `ssr.ml`
  - Svelte: `manifest.ml`, `codegen.ml`
  - Vue: `manifest.ml`

## [0.3.1] - 2026-01-27

### Fixed
- **Logger Safety**: Added `Logger.shutdown` to ensure logs are flushed before exit.
- **Backpressure Warning**: Documented blocking behavior of logger stream under extreme load.

## [0.3.0] - 2026-01-27

### Added
- **Pydantic-style Auto-Validation**: New `Type` DSL for combining OCaml types with validation schemas.
- **`Kirin.validated`**: A higher-order handler that automatically parses and validates JSON request bodies into OCaml records.
- **Validation Example App**: Demonstration of type-safe validation in `examples/validation_app`.

## [0.2.0] - 2026-01-27

### Added
- **GraphQL Relay Support** (`kirin.graphql_relay`): Global ID, Connections, and Cursor-based pagination.
- **ReScript Integration**: Official example for using Kirin with ReScript and Relay.
- **Relay Example App**: Full-stack demonstration in `examples/relay_app`.

## [0.1.0] - 2026-01-24

### Added

#### Core Framework
- Direct-style async web framework built on OCaml 5.x and Eio
- Type-safe routing with path parameters (`:name` syntax)
- Middleware composition with `@@` operator
- WebSocket support (RFC 6455)
- Server-Sent Events (SSE)
- Template engine with Mustache-like syntax
- Cookie handling with HMAC signing
- File uploads (multipart form-data)
- Static file serving with MIME detection
- Rate limiting (token bucket)
- Compression (gzip/deflate)
- ETag caching

#### High-Performance Components
- Streaming I/O for large files
- Connection pool with health checks
- Backpressure flow control
- LRU cache with TTL
- Background job queue
- Domain-based parallelism

#### Authentication (`kirin.auth`)
- JWT tokens (HS256, RS256, ES256)
- OAuth 2.0 / OIDC
- Session management
- CSRF protection
- API keys
- Rate limiting per user

#### MCP Integration (`kirin.mcp`)
- Model Context Protocol server implementation
- Tool registration and execution
- Resource management
- SSE transport

#### API Documentation
- OpenAPI 3.0 spec generation
- Swagger UI integration

#### Internationalization (`kirin.i18n`)
- Message catalogs
- Locale detection
- Pluralization rules

#### Form Validation
- Type-safe validators
- Error messages
- Custom rules

#### Testing Utilities
- Mock requests/responses
- Assertion helpers
- Snapshot testing

#### Frontend SSR Integrations
- **React** (`kirin.react`) - 3-level integration (Static/Hydration/Full SSR)
- **HTMX** (`kirin.htmx`) - Server-side enhancement
- **tRPC** (`kirin.trpc`) - Type-safe RPC
- **TanStack** (`kirin.tanstack`) - Router & Query integration
- **Solid.js** (`kirin.solid`) - Fine-grained reactivity SSR
- **Svelte** (`kirin.svelte`) - Compiler-optimized SSR
- **Vue** (`kirin.vue`) - Options & Composition API SSR
- **Angular** (`kirin.angular`) - Full SSR with Universal
- **Qwik** (`kirin.qwik`) - Resumability-first SSR
- **Astro** (`kirin.astro`) - Islands architecture SSR
- **Preact** (`kirin.preact`) - Lightweight React alternative
- **Lit** (`kirin.lit`) - Web Components SSR
- **Alpine.js** (`kirin.alpine`) - Minimal reactivity SSR
- **Remix** (`kirin.remix`) - Full-stack React meta-framework

### Statistics
- **1,314 tests** passing
- **21 library modules**
- **10 example applications**

[0.1.0]: https://github.com/jeong-sik/kirin/releases/tag/v0.1.0

## [0.5.1] - 2026-02-02

### Added
- **Time_compat Module**: Eio-native timestamp API with Unix fallback
  - `Time_compat.set_clock` for global clock injection at startup
  - `Time_compat.now ()` replaces `Unix.gettimeofday ()` 
  - Prevents domain blocking in async context
