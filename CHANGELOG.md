# Changelog

All notable changes to Kirin will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

Source-incompatible changes and their migrations are listed in
[BREAKING-CHANGES.md](./BREAKING-CHANGES.md#unreleased).

### Security
- **MCP adapter**: `handle_post` re-raises `Eio.Cancel.Cancelled`. Any other handler exception is logged server-side, and the client gets a JSON-RPC `Internal_error` with the message `"Internal error"`. (#94)
- **Qwik, Astro**: a worker response that fails to decode returns the fixed message `"Worker response parse error"` (Qwik batches: `"Worker batch response parse error"`). The exception is logged server-side. (#95)
- **TanStack**: `Handler.default_error_handler` logs the exception and returns a plain-text 500 `Internal Server Error` without the exception text. `create_handler` passes handler exceptions to `config.error_handler` and re-raises `Eio.Cancel.Cancelled`. (#96)
- **Password**: a salt is 32 bytes from `/dev/urandom` instead of a hash of the time, `Random.int` and the PID. (#97)
- **Password**: the cost of a hash does not depend on the length of the password. Before, every iteration hashed the whole password again: with 1 MB an iteration took 6,900 µs of CPU time, with 8 bytes 2.5 µs, so one request could keep a core busy for more than an hour. Now it takes 1.2 µs for both (Apple M3 Max, OCaml 5.4.0). (#162)
- **Password**: `hash` and `verify` take an `Eio.Executor_pool.t` and compute there. Before, a login stopped every other request of its domain for more than a second of CPU time. (#162)
- **Random values**: WebRTC peer ids are `peer_` followed by 24 hex characters from `/dev/urandom`. The React CSP nonce uses 16 bytes from `/dev/urandom`. The new `Kirin.Secure_random` (`random_bytes`, `random_string`, `random_base64url`, `random_hex`) backs these values, the auth module and MCP session ids. (#98)
- **GraphQL**: `execute` returns `Error` when variables nest deeper than 64 levels. `handler`, `middleware` and `batched_handler` report it as a GraphQL error. (#101)
- **CSRF**: a rejected request gets the 403 body `CSRF validation failed`. The specific reason is logged as a warning. (#103)
- **JWT middleware**: the default `on_error` answers 401 with `{"error":"Unauthorized"}` and logs the reason for a rejected token. A missing token is not logged. A custom `~on_error` still receives the reason. (#104)
- **Static**: names that start with a dot, such as `.env` and `.git/config`, are not shown, unless `~hidden` names them. A link that leads out of the directory is not followed. Before, both were sent. (#107, #170)
- **Angular**: the pages that the engine makes have `Cache-Control: private, no-cache`, unless the configuration has another policy. Before, the default was `public, max-age=3600`. The engine gets the cookies of the request, so a CDN could have shown the page of one user to others. (#170)
- **WebSocket**: a handshake from a web page of another host gets a 403, unless `~origins` lets it in. A browser sends the cookies of its user along, whatever page asks. (#160)
- **Cookie**: `Cookie.make` declares a cookie with its attributes, and `set`, `get` and `delete` take that declaration. Before, `delete` did not know the domain, so a cookie with a domain or with a `__Host-` name stayed in the browser, and a logout logged nobody out. `make` raises `Invalid_argument` for a declaration that no browser would honour. (#109, #162)
- **Cookie**: every byte that a cookie cannot carry is escaped, and any value comes back unchanged. Before, `;` was sent as it is, so whoever chose the text of a value could add attributes such as `Domain` to the cookie. (#162)
- **Cookie**: cookies are `Secure` unless they are declared with `~secure:false`. (#162)
- **Signed cookies**: `Cookie.Signed` signs the name, the time and how long the value is valid (`valid_for`) together with the value. Before, the signature covered the value only: what an app signed for one cookie was accepted under any other name, and a stolen login cookie was valid until the key changed. The key is a value instead of a global, and `key ~previous` replaces it without logging anyone out. (#162)
- **Signed cookies**: when a request carries the name more than once, `get` takes the valid value that was set last. Before, it read the first cookie only, so a cookie that another subdomain planted could hide the real one. (#162)
- **Session**, **OAuth2**: the default cookies are named `__Host-kirin_session` and `__Host-oauth_state`. Before, another subdomain could set them and so log a user in to the account of an attacker. (#162)
- **ETag**: `If-Match` uses strong comparison, so a weak tag on either side does not match. `*` still matches. `generate` hashes with SHA-256 instead of MD5. (#111)
- **Session**: the middleware sets a session cookie whenever it creates a new session, including when the request carried an expired or evicted session id. Before, such a request created another server-side session on every call and the client kept the dead id. (#112)
- **OAuth2**: `verify_state` compares the state with `Eqaf.equal`, and the `oauth_state` cookie is `Secure`. (#115)
- **OAuth2**: a login state counts once. `verify_state` takes the function that answers the callback and removes the cookie from its response. Before, the same callback was accepted again for 10 minutes. (#136, #162)
- **JWT**: `decode` and `decode_unsafe` return `Error` instead of raising on malformed input. `decode` returns `Error "Invalid claim: <name>"` for a standard claim with the wrong JSON type, and treats a token as expired when `exp <= now`. New optional `?now` argument. (#116)
- **Response headers**: `Response.make`, `with_header`, `with_headers`, `redirect`, `stream` and `htmx` raise `Invalid_argument` when a header name or value has a character that HTTP does not allow there, such as a line break. The server checks every response and answers 500 instead of sending such a header. (#118)
- **SSE**: `event` and `with_id` raise `Invalid_argument` on CR or LF. `encode` splits `data` on CR, LF and CRLF. `Sse.event` is a private record. The Vue, Solid, Svelte, tRPC and React adapters write SSE through `Sse.encode`. (#126)
- **Rate limit**: `get_client_id`, the default key of `rate_limit`, is the connection's peer address. It used to be the first `X-Forwarded-For` entry, which any client can write, so a client could take a new bucket per request or spend someone else's. `X-Forwarded-For` is read only with `~proxy_hops:n`, and then only the entry `n` places left of the peer. `X-Real-IP` is not read. New `Request.peer`; `Request.make` takes `~peer`. (#125)
- **GraphQL Relay**: `connection_from_list` returns `Error` for a cursor it did not issue, a cursor outside the list, and a negative `first` or `last`, instead of reading a bad cursor as index 0. `first` and `last` are clamped to `?max_page_size` (default `default_max_page_size`, 1000). New `connection_error` and `connection_error_message`. (#114)
- **Multipart**: a form is read by the grammar of RFC 2046, and what goes wrong is a typed error with a status. Before, a form that was cut off lost its last part without an error, parts after the closing delimiter were read, a boundary inside a text ended the text, and a form with too many parts looked empty. Parts, header lines, fields and the whole form have limits. File names never have a directory or control characters. (#127, #163, #143, #145)
- **JSON bodies**: `Request.json_body` and `Kirin.json_body` accept JSON as RFC 8259 defines it, with at most 128 arrays and objects inside each other. `NaN`, `Infinity`, comments, invalid UTF-8 and numbers such as `1e400` are errors. Before, a `NaN` passed validation and made the answer a 500, and a deeply nested body took longer than its size explains. New `Kirin.Json`. GraphQL, MCP, tRPC, WebRTC signaling and JWT read JSON with it too. (#163, #141)
- **Schema**: replaces `Validation`. The time to read a value follows its size: before, a 632-byte body could keep a recursive `one_of` busy for minutes, and a list of wrong items cost quadratic time. A text matches a `pattern` or a `format` with all of it and not with one of its lines, so `^[a-z]+$` refuses a text with a line break. Numbers have to be finite, dates have to exist, and an unknown format does not compile. (#102, #113, #163, #139, #144)
- **Template**: `parse` reports a mistake with line, column and reason, and rendering takes a parsed template. Before, a section that was not closed with exactly `{{/if key}}` lost its condition and showed its content to everyone. (#164)
- **Template**: `interpolate` reads the text once and never looks into the values. Before, a value that held its own placeholder never returned and blocked the domain, and a value could print the value of another key. (#164)
- **I18n**: arguments of a translation are plain text. Before, a backslash in a value (a user name, a file path) raised an exception or changed the text, and one value could print another. (#164)
- **Db**: the log and the error messages have neither the parameters of a database address nor a part of its password. `connect` refuses an address in which a part of the password would be read as a host, a port or a path. Before, `safe_uri` kept `?password=...`. (#165)

### Fixed
- **Password**: PBKDF2 follows RFC 8018, so other libraries get the same result, and `pbkdf2` returns keys of any length. New hashes are stored as PHC strings, `$pbkdf2-sha256$i=600000,l=32$salt$hash`. Hashes of earlier releases still verify, and `needs_rehash` is `true` for them. `verify` returns `Error` for a damaged hash instead of `false`. (#137, #162)
- **Auth middleware**: `Middleware.session` takes `?cookie`. Before, it read `kirin_session` only, so an app that gave its session cookie another name was sent to `/login` on every request. (#162)
- **Cookie**: `get` and `get_all` read every `Cookie` header of a request. Before, they read the last one only. A response that sets or deletes the same cookie twice sends the last line only. (#162)
- **GraphQL**: `handler`, `middleware`, `introspection_handler` and `batched_handler` send a GraphQL error response as the body. Before, a resolver error on a non-null field, and any validation error, reached the client as the whole response turned into a string inside `errors[0].message`. `execute` returns every error as a GraphQL response object, including a parse error and over-deep variables, which used to be `` `String``. (#153)
- **Install**: `kirin` depends on the `mcp_protocol` opam package (>= 1.0.0) and its `mcp_protocol.eio` library. The `mcp_protocol_eio` package no longer exists in opam, so `opam install kirin` failed. (#81)
- **Tests**: the `with_eio` test helper sets the `Time_compat` clock, so the cache TTL, cache cleanup and metrics histogram tests pass. (#82)
- **Svelte, Solid**: data loaders receive the matched route parameters from `Request.params` instead of `[]`. The Solid `data_handler` and `data_routes` loaders take `params:Kirin.Request.params`. (#85)
- **I18n**: `set_fallback` raises `Invalid_argument` when the new link would close a fallback cycle, including `locale = fallback`. Before, looking up a missing key in a cycle never returned. (#106)
- **Template**: partial includes nest at most 32 deep and expand at most `max_partial_expansions` (100_000) times per render. An include past either limit renders as an empty string and logs one warning. Before, a cyclic `partials` resolver overflowed the stack. (#110)
- **Cache**: `create ~default_ttl`, `set ~ttl` and `get_or_set ~ttl` raise `Invalid_argument` for a NaN TTL. Before, such an entry never expired. (#117)
- **Cluster**: the supervisor waits `min_restart_interval` (default 1.0 s) before respawning a slot that crashed sooner than that. After `max_consecutive_crashes` (default 10) such crashes in a row, it stops the other workers and raises `Crash_loop`. A worker exits with status 0 when its entry point returns and 1 when it raises. (#119)
- **Jobs**: `retry_delay` is applied before each retry. A job waiting for its retry stays `Pending` in the queue and holds no worker. `stop` records such a job as `Failed` with its last exception. (#120)
- **Health**: a check that raises reports `Unhealthy` and the other checks still run. The exception text is logged, not served. `ready_handler` returns 503 after `set_ready t false`. New `ready_status`. (#121)
- **WebRTC signaling**: `leave_room` removes a room when its last peer leaves. `join_room`, `leave_room` and `get_peers` find rooms under the server mutex. New `room_exists`. (#122)
- **Backpressure**: a `Drop_newest` push on a full buffer discards the item instead of spinning. `Buffer.create` and `Channel.create` raise `Invalid_argument` when `capacity <= 0`. `Channel.close` wakes waiting `send` and `recv` calls, which raise `Channel_closed`. A `Buffer_overflow` no longer poisons the buffer mutex. (#123)
- **Compress**: Accept-Encoding is read as RFC 9110 says: names in any case, weights, `*` and `x-gzip`. (#124)
- **Shutdown**: `initiate` waits at most `timeout` seconds for active connections and returns as soon as the last one ends. It raises `Clock_not_set` when it has connections to drain and no `Time_compat` clock is set. (#128)
- **Server**: `Kirin.run` and `Server.serve` set the `Time_compat` clock, as `Kirin.start` already did. (#129)
- **Pool**: a connection whose borrower raised or was cancelled is closed. Before, it went back to the pool, and the next borrower could read the answer to someone else's request. (#165)
- **Backpressure**: `Window.create`, `reserve`, `release` and `update_size` raise `Invalid_argument` on sizes that would hang or corrupt the window. A window of size 0 is allowed, and `reserve` waits for `update_size`. `with_window` releases its reservation when the yield raises. (#130)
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
- **Shutdown**: the SIGTERM and SIGINT handlers only record the signal. `Shutdown.run` reacts in a fiber: it drains, runs the hooks, cancels `server_fn` and returns. A program that calls `setup_signals` without `run` no longer stops on those signals. (#149)
- **Server**: an exception raised by a route handler becomes a 500 with the body `{"error":"Internal server error"}`. The exception text goes to the server log only. Before, the exception reached cohttp-eio, which wrote no response and dropped the connection. (#91)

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
- **Response**: `stream_flow`, which was `Stream.flow_response`, runs its writer. Before, it sent an empty body. (#155)
- **Files**: `Kirin.file`, which was `Kirin.stream_file_inline`, sends Content-Length, and answers 404 when there is no regular file at the path. Before, a missing file was a 200 with a cut body. (#155)
- **Files**: a download can go on where it broke off, and a video can be moved forward: a request for a part of a file gets a 206 with that part. Before, it got the whole file again. (#170)
- **Files**: `Kirin.attachment` gives a download a name in any language (RFC 6266, RFC 8187). Before, `stream_file` put the bytes of the name into the header as they were, which some browsers garble. (#170)
- **Static**: only GET and HEAD get a file, `/docs/` is `docs/index.html`, and the path of a directory leads there. Before, a POST got the file too, and a directory was a 404. (#170)
- **Media types**: `Static` and downloads use one table. Before, each had its own, and they disagreed: a static `.woff` was `font/woff2`, and a static `.mjs` was `application/octet-stream`, which browsers refuse to run. (#170)
- **ETag**: a 304 has the headers that a cache takes over from it, such as Cache-Control and Vary, and it is an answer to GET and HEAD only. Before, it had an ETag only, and a POST that had created something could end as a 304. `If-None-Match: *` and tags with a comma in them count, and a response that has an ETag does not get a second one. (#170)
- **Compress**: the ETag of a compressed page ends in `-gzip`, and the plain page has `Vary: Accept-Encoding` too. Before, both forms had the same strong ETag, so a cache could join parts of both, and a CDN that had seen the plain page first gave it to everybody. (#170)
- **Compress**: a body that has a Content-Encoding and a response with `no-transform` stay as they are, and SVG is compressed. Before, the first two were compressed and SVG was not. A digest of the plain bytes (RFC 9530) is not sent with the compressed ones. (#170)
- **Compress**: a body of more than 64 KiB is compressed in steps, and other requests go on in between, or on another domain with `~pool`. Before, it held up its domain until it was done. (#170)
- **Cache**: `get_or_set` runs its function once for all callers that need the key at the same time, on every domain. When the request of the one that runs it ends early, another one takes over. Before, each caller ran it: when a popular entry expired, every request asked the database. (#170)
- **Cache**: every call but `remove_if` takes constant time. Before, a full cache looked at all of its entries for each new key. (#170)
- **Cache**: the function given to `remove_if` may use the cache. Before, a function given to `iter` or `fold` that did so blocked the cache for good. (#170)
- **Cache**: the age of an entry does not depend on the time of day, and a cache works before the server starts. (#170)
- **Fs_compat**: a file that cannot be read raises `Sys_error` with the path and the reason, in a server as in a test. Before, a server raised `Eio.Io`, which callers did not expect: a page without its Vite manifest was a 500 in the server only. (#170)
- **Fs_compat**: `save` puts a whole new file in the place of the old one. Before, it emptied the old one first: who read it at that moment got a part, and when the disk was full or the request ended, the old text was gone. Without Eio there was not even an error. (#170)
- **Fs_compat**: `load` in a server reads files that have no size, such as the ones in `/proc`. Before, they were empty. (#170)
- **Request**: `is_json` compares the whole media type: `application/problem+json` and `Application/JSON` are JSON, `application/jsonlines` is not. (#170)
- **SSE**: a client that has left, or that reads too slowly, holds nobody up. Before, it stayed in the `Broadcaster`, and when its queue was full, `broadcast` waited for ever. (#147, #161)
- **SSE**: a quiet stream sends a line every 15 seconds, and ends when the server stops. Before, a client that was gone was never noticed on a quiet stream. (#161)
- **MCP adapter**: `GET` answers 405, as MCP asks of a server that sends nothing on its own. Before, it opened an event stream on which nothing ever came. (#161)
- **Vue**: `Handler.auth_middleware` takes a `request_info`, so it can be used in `with_middleware`. `Handler.handle_streaming` sends one Content-Type. (#155)
- **tRPC**: a query sent by GET gets its `input`; before, it always got `null`. Input that is not JSON and a batch that is too long are answered with 400 instead of 500. (#163)
- **MCP adapter**: a body that is not JSON is answered with 400 instead of 200. (#163)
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
- **HTTP**: new library `kirin.http`, which reads HTTP/1.1 requests from a connection: `Target`, `Head`, `Framing`, `Body`. It refuses what two servers could read differently, such as Content-Length next to Transfer-Encoding. (#157)
- **HTTP**: `kirin.http` serves connections: `Listener`, `Connection`, `Response`, `Limits`. Every wait for a client has a limit. What a handler sends goes to the client from its own fiber, so nothing queues for a client that reads slowly. A client that leaves cancels its request. When the process has no descriptor left for a new connection, the listener waits and tries again. A 101 response gets the connection. (#158)
- **Schema**: one typed declaration reads JSON, a form with or without files, or a query string into an OCaml value and returns all errors with their paths and a closed variant of codes. It has optional fields, lists, unions with and without a tag, recursive schemas, own checks with `map`, and it writes itself down as JSON Schema 2020-12. `Kirin.Input` reads requests with it; `Kirin.validated_query` and `Kirin.validated_form` join `Kirin.validated`. (#163)
- **Forms**: `Kirin.Urlencoded.parse` reads the fields of a form as a list, `Kirin.Urlencoded.fields` as a sequence. `Request.query_fields` returns every parameter of the query string in order. (#163)
- **Multipart**: `Multipart.iter` gives each part to a function while it arrives, so an uploaded file need not fit into memory. (#163)
- **MCP transport**: `Transport.send_http_request` and `send_request` take `?clock` and `?timeout`. With both set, an HTTP request that gets no response in time raises `Transport_error` and its pending entry is removed. (#84)
- **MCP client**: `Client.create` and `Kirin_mcp.create_client` take `?deadline:(clock, seconds)`, applied to every request over the HTTP transport. The stdio transport ignores it. (#86)
- **Parallel**: `Pool.try_map`, `try_iter` and `try_reduce` return ``Error `Pool_shutdown`` instead of raising `Failure`. Each call reads the pool's active flag once. (#87)
- **Jobs**: `try_submit` returns ``Error `Queue_full`` or ``Error `Stopped`` instead of raising. `submit` after `stop` raises `Failure`. A full queue no longer poisons the queue mutex. (#88)
- **Jobs**: `try_status` and `try_wait` return ``Error `Unknown_job`` instead of raising, and `try_wait` returns ``Error `Stopped`` for a job left `Pending` by `stop`. `wait` can be cancelled. `cancel` and `clear` wake the waiters of the jobs they remove. (#89)
- **Parallel**: `try_race` returns ``Error `Empty_task_list`` for an empty list. The docs now state that `race` waits for every task and returns the first result in list order. (#90)
- **Response**: `Response.stream` takes `?length`, sent as Content-Length. A body that turns out longer or shorter closes the connection. New `Response.body_to_string`. (#155)
- **Server**: `Kirin.Limits` has a limit for every wait for a client, and for every size a client decides: idle connections, the head and the body of a request, a response the client does not take, the number of connections. A route can set its own with `Request.set_time_limit` and `Request.set_body_limit`. (#155, #159)
- **Server**: `run` and `serve` take `?stop`, a promise that ends the server after the running requests. (#159)
- **Request**: `Request.make` builds a request for a test from a method, a target, headers and a body. New `target` and `with_meth`. (#159)
- **WebSocket**: `Websocket.upgrade` serves a connection: a function receives and sends whole messages, and Kirin answers pings, sends its own, bounds what waits, and closes with a code. (#160)
- **Hub**: passes messages on to every subscriber, in any domain. `publish` never waits. A subscriber that is too slow, or comes back too late, is told how many messages it has missed. (#161)
- **SSE**: `Sse.follow` sends what is published in a hub. A new client gets a snapshot first, one that comes back goes on where it was, and one that has missed too much gets the snapshot again. `Sse.stream` is for a response with an end. (#161)
- **Response**: the function of a `Stream` body learns when the server wants to stop. (#161)
- **Response**: `Response.upgrade` answers with a 101 and hands the connection to a function. (#159)
- **Static**: `Static.load` reads a directory when the program starts, and `Static.url` gives a file a URL with its hash, which browsers keep for a year without asking. Files have ETags, ranges and a gzip form that is made once. With `~for_one_user:true` no CDN keeps them. `Static.live` looks at the disk for each request, for development and uploads. `Kirin.file` is a handler for one file. (#170)
- **Static**: `Static.page` answers all paths of an application in one page with its `index.html`. `Static.urls` lists the URLs with a hash, and `Static.version` is one text for all of them. (#170)
- **Conditional**: `Conditional.respond` looks at `If-Match`, `If-None-Match`, `If-Range` and `Range` before a handler makes its response, so a 304 costs no work and a lost update is a 412. `Kirin.etag` does the same for responses that are ready. `Etag.weak` makes the tag of a page from everything that the page depends on. (#170)
- **Cache**: `get_or_set_result` keeps an `Ok` and no `Error`, so a database that is away for a second is not away for as long as an entry lives. (#170)
- **Cache-Control**: `Kirin.cache_control` gives a group of routes a policy, which is a value and not a text. For a response that sets a cookie a public policy becomes a private one, and an error gets `no-store`. (#170)
- **Media_type**: the table of media types, which an application can extend. (#170)
- **Db**: `transaction ~isolation`, `stats`, `public_message` for responses, `statement_timeout`, `max_age`, and `prepared_statements = false` for proxies such as PgBouncer. An error about a missing driver names the package to add. (#165)
- **PostgreSQL**: new library `kirin.postgresql`, which is built when `caqti-driver-postgresql` is installed. `Kirin_postgresql.sqlstate` is the code of an error, by which an app recognises a transaction that has to run again. (#165)
- **Migrate**: `without_transaction` for statements such as `CREATE INDEX CONCURRENTLY`, and `mark_applied` for a database that has its tables already. `down` takes `Last n`, `Down_to version` or `All`. (#165)
- **OAuth2**: `try_parse_tokens` and `try_parse_user_info` return `Error` where `parse_tokens` and `parse_user_info` raise. An RFC 6749 error response becomes `Error "OAuth2 error response: <error>"`, followed by `": <error_description>"` when the provider sent one. (#93)

### Changed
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
- **Removed**: `Db_events`. Its listener never connected to a database: it made up a notification every five seconds. (#165)
- **Dependencies**: Kirin serves HTTP/1.1 with its own library `kirin.http`. `cohttp` and `cohttp-eio` are gone; `http` stays for methods, status codes and headers. (#159)
- **Dependencies**: `ws-direct-core` reads and writes WebSocket frames. (#160)
- **Dependencies**: Kirin requires OCaml >= 5.2 and `caqti` / `caqti-eio` >= 2.2.4 and < 3.0. CI builds on OCaml 5.2 and 5.4. (#133, #165)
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
