# Breaking Changes

This document lists breaking changes and how to migrate.

## Unreleased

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

### `Pool` lives in a switch, and `use` returns a `result`

`Pool.create` takes the switch in which the pool lives, a clock, and one
function that opens a connection (#PR). `Pool.use` returns a `result` with a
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

Removed: `acquire`, `release`, `use_pooled` and the `pooled` record (borrow
with `use`); `init`, `ensure_minimum`, `cleanup_idle`, `validate_all` and
`shutdown` (the pool does this by itself); `health_check_interval`, which
nothing read; `config` and `default_config`; `size`, `idle_count`,
`active_count` and `has_available` (use `stats`); `connection_info`;
`Pool_error` and `error_to_string` (use `error` and `pp_error`).

#### Migration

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
    Kirin.Response.make ~status:`Service_unavailable (`String "Try again later")

let pool =
  Kirin.Pool.create ~sw ~clock:(Eio.Stdenv.clock env) ~max_size:20 ~acquire_timeout:5.0
    ~check:Client.is_alive (connect address)
```

### `Db.connect` returns a database with its own connections

`Db.connect` returns a `Db.t`, which replaces the Caqti pool that `with_pool`
handed out (#PR). `use`, `transaction`, `health_check` and `Db_events.notify`
take it.

- `Db.error` is ``[ Caqti_error.t | `Pool_timeout | `Pool_closed ]``. Before, its
  constructors held only a text. `Caqti_error.cause` tells a unique violation
  from other errors. The function given to `use` and `transaction` may return
  errors of its own next to these.
- One statement may run for 15 seconds and a caller waits 10 seconds for a free
  connection, unless the config says otherwise. Before, there was no limit.
  `C.set_statement_timeout` changes the limit for the rest of a transaction or
  of `use`.
- `transaction` rolls back after an exception and after a cancellation too. In
  it, `start`, `commit` and `rollback` of the connection raise
  `Invalid_argument`. A transaction on SQLite takes the write lock when it
  starts.
- `C.fold_s` and `C.iter_s` read all rows before they call the function.

Removed: `with_pool`, `pool` and `pool_config` (use `connect`, `t` and `config`);
the old `connect`, which opened one connection without a pool (call
`Caqti_eio_unix.connect`); `parse_uri` (call `Uri.of_string`); `scheme_of_uri`
(call `Db.server`, or `Uri.scheme`); the constructors
`Connection_failed`, `Query_failed`, `Transaction_failed`, `Pool_exhausted`,
`Timeout` and `Invalid_uri`.

kirin requires `caqti` and `caqti-eio` 2.2.4 or later, and below 3.0.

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
  match Kirin.Db.use db (fun (module C) -> C.find_opt user_name id) with
  | Ok (Some name) -> Kirin.text name
  | Ok None -> Kirin.not_found ()
  | Error error ->
    Kirin.Logger.error "show_user: %s" (Kirin.Db.error_to_string error);
    Kirin.server_error ~body:(Kirin.Db.public_message error) ()

let main env sw =
  let config = { Kirin.Db.default_config with max_size = 20 } in
  Result.map serve (Kirin.Db.connect ~config ~sw ~env uri)
```

### `Migrate` runs a migration in a transaction, and `up` and `down` return a `result`

`up`, `down` and `status` take a `Db.t` and no `~scheme` (#PR). `up` and `down`
return the versions that they applied or rolled back, or a `failure` with the
versions that were finished before the error.

- A script and its record are one transaction. A script that contains `BEGIN`,
  `COMMIT` or `ROLLBACK` is refused.
- Every statement of a script runs. **On SQLite with Caqti older than 2.3,
  kirin 2 ran only the second one of several statements, and recorded the
  migration as applied.** Look at the databases that ran such scripts for what
  the other statements should have made, and add a migration for what is
  missing. On PostgreSQL kirin 2 ran all of them, but returned an error and did
  not record the migration, so the next `up` runs it again.
- `up` and `down` return an error if an applied script has changed, if a version
  in the database is not in the list, and if the list has a version twice.
  Before, `up` reported success.
- `status` also lists versions of the database that are not in the list.

The table `_kirin_migrations` and the checksums stay as they were.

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
  match Kirin.Migrate.up db migrations with
  | Ok versions -> Kirin.Logger.info "%d applied" (List.length versions)
  | Error failure -> failwith (Kirin.Migrate.failure_to_string failure)

let undo_two db = Kirin.Migrate.down db migrations (Kirin.Migrate.Last 2)
```

If `up` returns `Changed_script` for a script whose text changed without a
different effect, give the recorded checksum, which is in the table:

```ocaml
let create_users =
  Kirin.Migrate.migration_with_checksum ~version:1 ~name:"create_users"
    ~up:"CREATE TABLE users (id INTEGER PRIMARY KEY) -- the accounts"
    ~down:"DROP TABLE users" ~checksum:"3499613a544f76f9dd4a717c6e6ea122"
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
