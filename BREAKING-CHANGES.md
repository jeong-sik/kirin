# Breaking Changes

This document lists breaking changes and how to migrate.

## Unreleased

### Templates are parsed once, and a mistake in a template is an error

`Template.render`, `Template.html`, `Kirin.template_render` and
`Kirin.template_html` take a parsed template, not a string (#PR).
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
let page = Kirin.template_parse_exn
  "{{#if admin}}<a href=/admin>{{label}}</a>{{/if}}{{> footer}}"
let footer = Kirin.template_parse_exn "<footer>{{site}}</footer>"
let partials = function "footer" -> Some footer | _ -> None
let handler _req = Kirin.template_html ~partials context page

(* After: a template from a file *)
let load path =
  match Kirin.template_parse (Kirin.Fs_compat.load path) with
  | Ok page -> page
  | Error e -> failwith (path ^ ": " ^ Kirin.Template.error_to_string e)
```

### The locale is an argument, and an I18n catalogue does not change

`I18n.set_locale`, `I18n.current_locale` and `I18n.set_locale_from_header` are
removed (#PR). They kept the locale of a request in the catalogue, which all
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
  |> Response.with_header "vary" "Accept-Language"
```

### Plural forms: `Two`, and no English rule for unknown languages

`I18n.plural_category` returns an option, and the type has a new constructor
`Two` (#PR). `None` means that kirin has no rule for the language; such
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

`I18n.load_json` and `I18n.load_directory` return a `Result` (#PR). They used to
raise for a missing file or broken JSON, and to skip every value that was not a
string.

Nested objects are groups now: `{"nav": {"home": "Home"}}` has the key
`nav.home`. An object with no other names than `zero`, `one`, `two`, `few`,
`many` and `other` holds plural forms. These are errors:

- a value that is a number, a boolean, a list or `null`;
- a `{{` that is not closed, as in `Hello {{name}`;
- plural forms without `other`, or for a language without a plural rule;
- next to `other` and another plural form, a name that is none, such as `=0`;
- a key that is there twice;
- a file name that is no language tag, such as `ko_KR.json` or `common.json`;
- a directory without a `.json` file.

`I18n.add_translations` and `I18n.add_plural` raise `Invalid_argument` for a text
with a `{{` that is not closed.

#### Migration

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
language tag, not the first two letters (#PR). A request for a region finds the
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

```ocaml
(* Before: "ko-US" found this one *)
I18n.add_translations "ko-KR" texts

(* After: "ko-US", "ko-KR" and "ko" find this one *)
I18n.add_translations "ko" texts
```

### Numbers, amounts and dates are written as in CLDR

`I18n.format_number`, `I18n.format_currency` and `I18n.format_date` keep their
types and return other texts (#PR):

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

```ocaml
(* Before *)
assert (I18n.format_currency ~locale:"de" ~currency:"EUR" 99.99 = "99,99 €")

(* After *)
assert (I18n.format_currency ~locale:"de" ~currency:"EUR" 99.99 = "99,99\u{a0}€")
```

### A streamed body is a function, and only the server frames it

`Response.body` was `String | Stream of string option Eio.Stream.t |
Producer of (string option Eio.Stream.t -> unit)`. It is now (#155):

```ocaml
type body =
  | String of string
  | Stream of { length : int option; write : (string -> unit) -> unit }
```

`write send` calls `send` for every chunk and returns when the body is
complete. There is no queue and no `None` at the end. `send` returns once the
client's connection took the chunk.

`Kirin.stream`, `Stream.response` and `Sse.response` are called as before.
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
- When a client closes the connection while a body is streamed, the producer
  is cancelled at once. This includes a client that closes only its sending
  side, such as `nc -N`.
- A client that takes none of the response for `write_timeout` seconds
  (default 60) loses the connection.

Also removed: `stream_read_timeout` in `Server.config` and `Kirin.start`,
`Stream.write_to_buffer`, `Stream.to_response`, `Kirin.stream_to_response`,
`Stream.encode_chunk`, `Stream.final_chunk`,
`Kirin_solid.Streaming.format_chunk` and `end_chunk`,
`Kirin_vue.Streaming.encode_chunked` and `encode_chunked_end`.
`Kirin_vue.Streaming.finish` returns `unit`.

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

### OAuth2 state cookie is `Secure` by default

`Oauth2.login_handler` now sets the `oauth_state` cookie with the `Secure`
attribute. Pass `~secure:false` to turn it off.

A browser does not store a `Secure` cookie that arrives over plain HTTP. The
callback then has no `oauth_state` cookie, and `Oauth2.verify_state` returns
`false` on every login.

Chrome (89+) and Firefox (75+) make an exception for `http://localhost`.
Safari has historically dropped the cookie even there. Any other plain-HTTP
host (a LAN IP, a `*.local` name, a dev domain without TLS) always drops it.

#### Migration

Keep the default in production, where the callback is served over HTTPS.
For plain-HTTP development, opt out explicitly:

```ocaml
(* Before *)
let login = Oauth2.login_handler provider ()

(* After: plain-HTTP development only *)
let login = Oauth2.login_handler provider ~secure:false ()
```

### `Sse.event` is a private record

`Sse.event` is now declared `private` (#126). Code can still read its
fields and match on it. Code that builds an event with record syntax, or
copies one with `{ e with ... }`, no longer compiles.

Build events with `data`, `event`, `event_typed`, `with_id` and
`with_retry`. `event`, `event_typed` and `with_id` raise
`Invalid_argument` when the type or id contains CR or LF. A line break
there would add lines to the SSE stream.

#### Migration

```ocaml
(* Before *)
let e = { Kirin.Sse.event = Some "tick"; data = "1"; id = Some "42"; retry = None }
let next = { e with id = Some "43" }

(* After *)
let e = Kirin.Sse.event "tick" "1" |> Kirin.Sse.with_id "42"
let next = Kirin.Sse.with_id "43" e
```

### `Jobs.job` has a new field

The `'a Jobs.job` record has a new field,
`mutable pending_retry : retry option` (#120). It is `Some` while a
failed job waits in the queue for its retry. Records are reachable
through the public `jobs` field of `'a Jobs.t`.

Code that builds a `'a Jobs.job` record no longer compiles. A record
pattern that names every field without `; _` now triggers warning 9.
That warning is an error when warnings are errors, as in dune's default
dev profile.

#### Migration

```ocaml
(* Before: the pattern names every field *)
let describe { Kirin.Jobs.id; retries; max_retries; task = _; priority = _;
               status = _; created_at = _; started_at = _; completed_at = _ } =
  Printf.sprintf "%s %d/%d" id retries max_retries

(* After: end the pattern with "; _" *)
let describe { Kirin.Jobs.id; retries; max_retries; _ } =
  Printf.sprintf "%s %d/%d" id retries max_retries
```

### `Jobs` fails calls that used to hang, and waits `retry_delay` before a retry

Three behaviors changed (#88, #89, #120):

- `Jobs.submit` raises `Failure "Job queue stopped"` after `Jobs.stop`.
  Before, it returned an id for a job that no worker would run.
- `Jobs.wait` raises `Failure` when the job is removed by `cancel` or
  `clear`, or is still `Pending` after `stop`. Before, `wait` could
  block forever in these cases.
- A failed job waits `retry_delay` seconds (default 1.0) before each
  retry. Before, `retry_delay` was ignored and retries ran at once.
  `Jobs.create` raises `Invalid_argument` when `retry_delay` is negative
  or not finite.

Code that submits during shutdown, or waits on a job another fiber may
cancel, must handle the new `Failure`. `try_submit` and `try_wait`
return these cases as `Error`.

#### Migration

```ocaml
(* Before *)
let run q task = Kirin.Jobs.wait q (Kirin.Jobs.submit q task)

(* After *)
let run q task =
  match Kirin.Jobs.try_submit q task with
  | Error (`Queue_full | `Stopped as reason) -> Error reason
  | Ok id -> Kirin.Jobs.try_wait q id

(* After: keep immediate retries *)
let q = Kirin.Jobs.create ~sw ~clock ~retry_delay:0.0 ()
```

### `Pool.error` has a new constructor, and `Pool.acquire` needs a clock to wait

`Pool.error` has a new constructor, `Clock_not_set` (#129). A `match`
on `Pool.error` that lists every constructor is no longer exhaustive.

`Pool.acquire` now waits at most `max_wait_time` seconds on the
`Time_compat` clock. When the pool is exhausted and no clock is set, it
raises `Pool_error Clock_not_set` at once. Before, it waited without a
clock until a connection was released. A call that does not have to wait
needs no clock.

`Kirin.start`, `Kirin.run` and `Server.serve` set the clock. Code that
uses a pool outside them, such as a CLI tool, a worker process or a
test, must set it first.

#### Migration

```ocaml
(* Before *)
let describe = Kirin.Pool.(function
  | Timeout -> "timeout"
  | Pool_exhausted -> "exhausted"
  | Connection_failed msg -> msg
  | Validation_failed -> "validation failed")

(* After *)
let describe = Kirin.Pool.(function
  | Timeout -> "timeout"
  | Pool_exhausted -> "exhausted"
  | Connection_failed msg -> msg
  | Validation_failed -> "validation failed"
  | Clock_not_set -> "Time_compat clock not set")

(* After: outside Kirin.start and Kirin.run, set the clock before the pool waits *)
let () =
  Eio_main.run @@ fun env ->
  Kirin.Time_compat.set_clock (Eio.Stdenv.clock env);
  run_batch env
```

### `Shutdown` needs a clock to drain, and `setup_signals` alone no longer stops the program

Two behaviors changed (#128, #149):

- `Shutdown.initiate`, and so `Shutdown.run`, raise the new exception
  `Shutdown.Clock_not_set` when connections are still active and no
  `Time_compat` clock is set. The state stays `Running`. Before,
  `initiate` did not need a clock.
- The SIGTERM and SIGINT handlers that `Shutdown.setup_signals` installs
  only record the signal, and `Shutdown.run` reacts to it. Before, the
  handlers ran the shutdown inside the signal handler, which raised from
  Eio (`Effect.Unhandled`) instead of draining. A program that calls
  `setup_signals` without `run` now keeps running after SIGTERM or
  SIGINT.

`Shutdown.run` now drains, runs the hooks, cancels `server_fn` and
returns. Set the clock before `Shutdown.run`, as the module example
does.

#### Migration

```ocaml
(* Before: signal handlers installed by hand *)
Kirin.Shutdown.setup_signals shutdown;
Kirin.run ~sw ~env (Kirin.Shutdown.middleware shutdown routes)

(* After: Shutdown.run serves until SIGTERM or SIGINT, then drains and returns *)
Kirin.Time_compat.set_clock (Eio.Stdenv.clock env);
Kirin.Shutdown.run shutdown (fun () ->
  Kirin.run ~sw ~env (Kirin.Shutdown.middleware shutdown routes))
```

### `Cluster.start` stops after repeated fast crashes

`Cluster.start` now raises `Cluster.Crash_loop { worker; crashes }` when
one worker slot dies `max_consecutive_crashes` times in a row (default
10), each time within `min_restart_interval` seconds of its spawn
(default 1.0) (#119). Any exit counts, including an entry point that
returns. `start` first sends SIGTERM to the other workers and waits for
them to exit. Before this change, the supervisor respawned a dying
worker at once, forever.

Two smaller changes come with it:

- `start` raises `Invalid_argument` when `workers < 0`. Before, a
  negative count meant one worker per CPU, as `0` still does.
- A worker whose entry point raises exits with status 1. Before, it
  exited with status 0.

A deployment that relied on endless respawns during a short outage, such
as a database that is down for a minute, now exits. The process
supervisor (systemd, Kubernetes) must restart it, or the caller must
raise the limits.

#### Migration

```ocaml
(* Before: respawned forever *)
let () = Kirin.Cluster.start ~workers:4 serve

(* After: allow a longer crash loop, and exit non-zero when it gives up *)
let () =
  try
    Kirin.Cluster.start ~workers:4 ~min_restart_interval:2.0
      ~max_consecutive_crashes:30 serve
  with Kirin.Cluster.Crash_loop { worker; crashes } ->
    prerr_endline (Printf.sprintf "worker %d crashed %d times in a row" worker crashes);
    exit 1
```

### `Jwt.decode` rejects claims with the wrong JSON type

`Jwt.decode` now returns `Error "Invalid claim: <name>"` when a standard
claim has the wrong JSON type (#116). `iss`, `sub`, `aud` and `jti` must
be a string or `null`. `exp`, `nbf` and `iat` must be a finite number or
`null`. Before, a non-number `exp`, `nbf` or `iat` was read as absent.
A token with `"exp": "1767225600"` therefore never expired.

A token is also expired when `exp` equals the current time
(`exp <= now`). Before, it was accepted at that instant.

`Jwt.encode ~exp` writes a number. A token is affected when its payload
carries a time claim as a string, either through `~payload` or from
another issuer.

#### Migration

```ocaml
(* Before: decode accepted this token, and it never expired *)
let token =
  Kirin_auth.Jwt.encode ~secret
    ~payload:(`Assoc [ ("sub", `String "u1"); ("exp", `String "1767225600") ]) ()

(* After: decode returns Error "Invalid claim: exp" for the token above.
   Pass time claims as numbers. *)
let token =
  Kirin_auth.Jwt.encode ~secret ~payload:(`Assoc [ ("sub", `String "u1") ])
    ~exp:1767225600.0 ()
```

### The JWT middleware no longer sends the rejection reason

`Kirin_auth.Middleware.jwt` and `jwt_with_claims` now answer a rejected
request with 401 `{"error":"Unauthorized"}` when `~on_error` is not
given (#104). Before, the body carried the reason, such as
`{"error":"Token expired"}`. The reason is logged as a warning instead.

A client that read the reason, for example to refresh on
`Token expired`, now gets the same body for every failure. Treat every
401 as a reason to refresh, or pass `~on_error` to choose what the
client sees. `~on_error` still receives the reason.

#### Migration

```ocaml
(* Before: the default body named the reason *)
let protected = Kirin_auth.Middleware.jwt ~secret handler

(* After: send a reason code for an expired token only *)
let on_error _req msg =
  let code = if msg = "Token expired" then "token_expired" else "unauthorized" in
  Kirin.Response.json ~status:`Unauthorized (`Assoc [ ("error", `String code) ])

let protected = Kirin_auth.Middleware.jwt ~secret ~on_error handler
```

### Header values with CR, LF or NUL raise `Invalid_argument`

Functions that put a caller's string into a response header now raise
`Invalid_argument` when the string contains CR, LF or NUL (#109, #118):

- `Response.make`, `with_header`, `with_headers`, `redirect`, `stream`
  and `htmx`
- `Cookie.build_set_cookie`, and `Cookie.set` and `Cookie.delete`
  through it, for the name, `path`, `domain` and `expires`
- `Stream.file_response` and `Stream.file_inline`, for `filename` and
  `content_type`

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

(* After: with_header raises Invalid_argument on CR, LF or NUL *)
let has_line_break s = String.exists (fun c -> c = '\r' || c = '\n' || c = '\000') s

let tag name resp =
  if has_line_break name then Kirin.Response.bad_request ()
  else Kirin.Response.with_header "X-User" name resp
```

### `Static.static` no longer follows symlinks out of `dir`

`Static.static` resolves each requested file with `Unix.realpath` and
serves it only when the real path is inside `dir` (#107). A symlink
under `dir` that points outside it now falls through to the next
handler, usually a 404. Before, the target was served. A symlink whose
target stays inside `dir` still works, and `dir` itself may be a
symlink.

A deployment that links an outside directory into the static root, such
as `public/uploads -> /var/lib/app/uploads`, stops serving those files.

#### Migration

```ocaml
(* Before: public/uploads is a symlink to /var/lib/app/uploads *)
let app = Kirin.Static.static "/static" ~dir:"public" routes

(* After: serve the target directory under its own prefix *)
let app =
  Kirin.Static.static "/static/uploads" ~dir:"/var/lib/app/uploads"
    (Kirin.Static.static "/static" ~dir:"public" routes)
```

### `Websocket.decode_frame` rejects frames over 16 MiB

`Websocket.decode_frame` and `Kirin.ws_decode` now return `Error` for a
frame whose announced payload is larger than `max_payload_size` (#108).
The default is `Websocket.default_max_payload_size`, 16 MiB. Before, any
length was accepted, and the caller buffered as many bytes as the
client announced.

An application that receives frames over 16 MiB must pass a larger cap.

#### Migration

```ocaml
(* Before *)
let decode buf = Kirin.Websocket.decode_frame buf

(* After: allow frames up to 64 MiB *)
let decode buf = Kirin.Websocket.decode_frame ~max_payload_size:(64 * 1024 * 1024) buf
```

### `Multipart` drops bodies with more than 1000 parts and rejects invalid boundaries

`Multipart.parse` and `Multipart.from_request` stop at `max_parts`
parts (#127). The default is `Multipart.default_max_parts`, 1000. A
body with more parts parses to a multipart with no parts, not a
truncated one. The result looks the same as an empty form.

`Multipart.extract_boundary` returns `None` for a boundary that is
empty, longer than 70 characters, ends in a space or uses characters
outside RFC 2046. `from_request` then returns `None`. Before, any
boundary was accepted.

#### Migration

```ocaml
(* Before *)
let form = Kirin.Multipart.from_request req

(* After: accept forms with up to 5000 parts *)
let form = Kirin.Multipart.from_request ~max_parts:5000 req
```

### `Backpressure.Window` rejects sizes it used to accept

`Backpressure.Window` now checks its arguments and raises
`Invalid_argument` (#130):

- `create`, when `max_size <= 0`, `initial_size < 0` or
  `initial_size > max_size`. Before, `create ~initial_size:2_097_152 ()`
  worked with the default `max_size` of 1048576.
- `reserve`, when `amount <= 0` or `amount > max_size`. Before,
  `reserve w 0` returned at once, so `with_window ~item_size:0` worked.
- `release` and `update_size`, when the amount is negative.

`Buffer.create` and `Channel.create` also raise `Invalid_argument` when
`capacity <= 0` (#123). Before, such a buffer hung or spun on its first
push.

#### Migration

```ocaml
(* Before: initial_size above the default max_size *)
let w = Kirin.Backpressure.Window.create ~initial_size:2_097_152 ()

(* After: raise max_size with it *)
let w = Kirin.Backpressure.Window.create ~initial_size:2_097_152 ~max_size:2_097_152 ()
```

### `WebRTC.Signaling` drops a room when its last peer leaves

`leave_room` now removes a room from `server.rooms` when its last peer
leaves (#122). A `room` returned by `get_or_create_room` is a snapshot.
A peer added to it directly after the room was dropped is not seen by
`get_peers` or `room_exists`. Before, rooms were never removed, so a
handle stayed valid.

#### Migration

```ocaml
(* Before *)
let room = Kirin.WebRTC.Signaling.get_or_create_room server "r1" in
Hashtbl.replace room.Kirin.WebRTC.Signaling.peers "p2" ()

(* After: join through the server *)
Kirin.WebRTC.Signaling.join_room server ~room_id:"r1" ~peer_id:"p2"
```

### TanStack `default_error_handler` takes a request and hides the exception

`Kirin_tanstack.Handler.default_error_handler` changed from
`exn -> 'a -> Kirin.Response.t` to
`exn -> Kirin.Request.t -> Kirin.Response.t` (#96). A call whose second
argument is not a `Kirin.Request.t` no longer compiles.

It also returns a different response: a plain-text 500
`Internal Server Error` without the exception text. Before, it returned
an HTML page with the exception inside `<pre>`. The exception is logged
server-side.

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

### `Kirin_mcp.Client.t` has a new field

The `Kirin_mcp.Client.t` record has a new field,
`default_deadline : deadline option` (#86). Code that builds a
`Client.t` record no longer compiles. `Client.create transport` and
`Kirin_mcp.create_client transport` compile unchanged. Both take a new
optional `?deadline`.

#### Migration

```ocaml
(* Before *)
let client =
  { Kirin_mcp.Client.transport; server_capabilities = None;
    server_info = None; request_id = 0 }

(* After *)
let client = Kirin_mcp.Client.create transport
```

### Rate limit keys on the peer address; `Request.make` takes `~peer`

`Request.t` has a new field, `peer : Eio.Net.Sockaddr.stream`, the address
of the connection the request arrived on (#125). `Request.make` takes it as
`~peer`; the server passes the address it accepted. Code that builds
requests itself, usually in tests, passes an address:

```ocaml
(* Before *)
let req = Kirin.Request.make ~raw ~body_source

(* After *)
let loopback : Eio.Net.Sockaddr.stream = `Tcp (Eio.Net.Ipaddr.V4.loopback, 0)
let req = Kirin.Request.make ~peer:loopback ~raw ~body_source
```

`Ratelimit.get_client_id`, the default key of `rate_limit`, now returns the
peer's IP address. It used to return the first `X-Forwarded-For` entry,
then `X-Real-IP`, then `"unknown"`.

#### Migration

Behind a reverse proxy, every request now comes from the proxy's address,
so all clients share one bucket. Pass the number of proxies that append to
`X-Forwarded-For`:

```ocaml
(* Before *)
let app = Kirin.rate_limit ~config handler

(* After: behind one proxy (nginx with proxy_add_x_forwarded_for, an ALB) *)
let app =
  Kirin.rate_limit ~config
    ~get_key:(Kirin.Ratelimit.get_client_id ~proxy_hops:1)
    handler
```

Set `proxy_hops` only when clients cannot reach the server directly. A
proxy that sets only `X-Real-IP` needs a custom `~get_key`.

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

```ocaml
(* Before *)
field "users" ~typ:(non_null user_connection)
  ~args:(Graphql_relay.args ())
  ~resolve:(fun _ () first after last before ->
    Graphql_relay.(connection_from_list users (get_args first after last before)))

(* After *)
io_field "users" ~typ:(non_null user_connection)
  ~args:(Graphql_relay.args ())
  ~resolve:(fun _ () first after last before ->
    Graphql_relay.(
      connection_from_list users (get_args first after last before)
      |> Result.map_error connection_error_message))
```

### `Graphql.execute` errors are GraphQL response objects

`Graphql.execute` used to return `` Error (`String msg) `` for a query that
does not parse and for variables nested deeper than 64 levels (#153). It
now returns `` Error (`Assoc [("errors", `List [`Assoc [("message", `String msg)]])]) ``,
the shape the graphql library already used for its own errors. The type
is unchanged, so code that matches `` `String `` still compiles and falls
through to its other branch.

#### Migration

```ocaml
(* Before *)
match Graphql.execute schema ~ctx ~query () with
| Error (`String msg) -> log msg
| Error json -> log (Yojson.Basic.to_string json)
| Ok _ -> ...

(* After: every Error is a response object; send it, or read its errors *)
match Graphql.execute schema ~ctx ~query () with
| Error response -> Response.json ~status:`Bad_request (Graphql.basic_to_safe response)
| Ok _ -> ...
```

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
