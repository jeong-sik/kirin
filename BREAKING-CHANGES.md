# Breaking Changes

This document lists breaking changes and how to migrate.

## Unreleased

### Kirin serves HTTP itself, and its limits are in one place

`cohttp` and `cohttp-eio` are gone (#159). `Kirin.start`, `Kirin.run`,
`Kirin.Server.serve` and handlers are written as before. These parts changed:

**Limits.** The settings of the server that say how long it waits for a client,
and how much it takes, are one record, `Kirin.Limits.t`. `Server.config` has it
as `limits`, and `Kirin.start` takes `?limits`.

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
let () = Kirin.start ~limits routes
```

A single route can have its own: call `Request.set_time_limit` or
`Request.set_body_limit` in its handler.

There are limits where there were none: 75 seconds for a connection between two
requests, 10 seconds and 64 KiB for the head of a request, 20 seconds and one
more for every 500 bytes for its body, 1,000 open connections
(`config.max_connections`). A client that uploads slower than that gets a 408.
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
- An error of the server is JSON, `{"error":"..."}`, for malformed requests too.
  The 413 has no `max_bytes` any more; its text says the limit.
- After a 500 the connection goes on, if the rest of the request could be read.
- A handler that reads the body of a request with `Expect: 100-continue` makes
  the server send `100 Continue`.
- Every response has a `Date`.

### `json_body` is strict and returns a typed error

`Request.json_body` and `Kirin.json_body` return `Error of Kirin.Json.error`
instead of `` Error (`Json_parse_error message) `` (#163). The error has the
position and a closed variant for the reason; `Json.error_message` makes one
line of text from it.

Some bodies that Yojson reads are now refused: `NaN`, `Infinity`, comments,
numbers such as `1e400`, invalid UTF-8, half of a surrogate pair in a `\u`
escape, and more than 128 arrays and objects inside each other. The handlers for
GraphQL, MCP and tRPC, `Webrtc.Signaling.decode_message` and `Jwt.decode` refuse
the same texts.

#### Migration

```ocaml
(* Before *)
match Kirin.json_body req with
| Ok json -> handle json
| Error (`Json_parse_error message) -> Kirin.bad_request ~body:message ()

(* After *)
match Kirin.json_body req with
| Ok json -> handle json
| Error e -> Kirin.bad_request ~body:(Kirin.Json.error_message e) ()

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
  ...
```

### `query_all` returns a list of every value

`Request.query_all` returns `string list` instead of `string list option`
(#163).

The old function stopped at the first field with the name and split its value
at commas: `?tag=a,b&tag=c` gave `Some ["a"; "b"]`. Now each field with the
name is one value, in the order sent, and a name that was not sent gives `[]`.

`Request.query`, `Kirin.query` and `Kirin.query_opt` still return the first
value, unsplit. In all of them, bytes that are not UTF-8 now arrive as U+FFFD,
as they do in a form.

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

let create = Kirin.validated (Kirin.Schema.obj user) (fun user _req -> ...)
let search = Kirin.validated_query paging (fun paging req -> ...)
let submit = Kirin.validated_form user (fun user _req -> ...)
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

The answer to a request that does not fit has the same shape and the same codes
as before, with these exceptions:

- `one_of_none` and `one_of_multiple` are gone with `one_of`, `mapping_error` is
  `custom_validation`, and `schema_too_deep` is `parse_error`.
- A body that is not JSON gets a list of errors like any other, with the code
  `parse_error`, instead of `{"error":"Invalid JSON"}`.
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

### Templates are parsed once, and a mistake in a template is an error

`Template.render`, `Template.html`, `Kirin.template_render` and
`Kirin.template_html` take a parsed template, not a string (#164).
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
  | Stream of { length : int option; write : streamed -> unit }
  | Upgrade of (upgraded -> unit)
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
  link in a mail, there is `Kirin_auth.Jwt`; see the second example. An app that
  still has to accept the links it has sent before needs a copy of the old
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

A link in a mail says what it is for in `aud`, so that a token for something else
does not pass:

```ocaml
(* Before *)
let link user = user ^ "." ^ Kirin.Cookie.sign user
let user_of_link text = Kirin.Cookie.verify text

(* After *)
let secret = Sys.getenv "LINK_SECRET"

let link user =
  let exp = Unix.time () +. (30. *. 86400.) in
  Kirin_auth.Jwt.encode ~secret ~aud:"unsubscribe" ~sub:user ~exp ~payload:(`Assoc []) ()

let user_of_link text =
  match Kirin_auth.Jwt.decode ~secret text with
  | Ok { claims = { aud = Some "unsubscribe"; sub; _ }; _ } -> sub
  | Ok _ | Error _ -> None
```

### `Oauth2.verify_state` answers the callback

`verify_state` returned a `bool` and left the state cookie in the browser. It
now takes the function that answers the callback, and removes the cookie from
the response that this function returns for a valid state (#136, #162). The
function gets `Ok ()`, ``Error `Missing`` or ``Error `Mismatch``.
`login_handler` takes a `Request.t`, not a value of any type.

The state cookie is named `__Host-oauth_state` instead of `oauth_state`, so that
other subdomains cannot set it (#162). A login that is under way during the update
ends with ``Error `Missing`` and has to be started again.

The cookie is `Secure` (#115). A browser drops it when it arrives over plain
HTTP, and every login ends with ``Error `Missing``. For development over plain
HTTP, pass a cookie that is declared with `~secure:false` to both functions.

#### Migration

```ocaml
(* Before *)
let callback req =
  if Oauth2.verify_state req (Kirin.query "state" req) then finish_login req
  else Kirin.redirect "/login"

(* After *)
let callback req =
  Oauth2.verify_state req (Kirin.query "state" req) (function
    | Ok () -> finish_login req
    | Error (`Missing | `Mismatch) -> Kirin.redirect "/login")

(* After: development over plain HTTP *)
let state_cookie = Kirin.Cookie.make ~secure:false ~max_age:600 "oauth_state"
let login = Oauth2.login_handler provider ~state_cookie ()
let callback req =
  Oauth2.verify_state ~state_cookie req (Kirin.query "state" req) (function
    | Ok () -> finish_login req
    | Error (`Missing | `Mismatch) -> Kirin.redirect "/login")
```

### `Session` takes a declared cookie

`Session.middleware`, `get_id`, `get_id_from_request`, `set_session_cookie`
and `clear_session_cookie` take `?cookie` instead of `?cookie_name`, `?path`,
`?secure`, `?http_only`, `?same_site` and `?max_age` (#162).
`Session.default_cookie_name` is gone. `Middleware.session`, which read
`kirin_session` only, takes `?cookie` too. An app that passes a cookie to one of
these functions passes it to all of them.

The default, `Session.default_cookie`, has the attributes of before and a new name:
`__Host-kirin_session` instead of `kirin_session`, so that other subdomains cannot
set it. **Sessions of the old name end with the update.** An app whose store keeps
sessions over a restart can go on with them by passing a cookie of the old name.

#### Migration

```ocaml
(* Before *)
let sessions = Session.middleware ~cookie_name:"sid" ~secure:false store

(* After *)
let cookie = Kirin.Cookie.make ~secure:false ~same_site:`Strict "sid"
let sessions = Session.middleware ~cookie store
let members_only handler = Middleware.session ~store ~cookie handler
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
bytes there is `Kirin.Secure_random`, for the comparison `Eqaf.equal` from the
`eqaf` library.

#### Migration

An app that uses `Kirin.start` has no pool to pass. It starts Eio itself and
serves with `Kirin.run`, which serves from one domain.
[docs/API.md](./docs/API.md#passwords) shows how to serve from several, as
`Kirin.start` does. `Kirin.run` listens on port 8000; another port goes into
`~config`:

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

### `GET` on the MCP route is a 405

It answered with an event stream on which nothing ever came (#161). MCP
2025-11-25 has the 405 for a server that sends nothing on its own.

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
  Kirin.Pool.create ~sw ~clock:(Eio.Stdenv.mono_clock env) ~max_size:20
    ~acquire_timeout:5.0 ~check:Client.is_alive (connect address)
```

### `Db.connect` returns a database with its own connections

`Db.connect` returns a `Db.t`, which replaces the Caqti pool that `with_pool`
handed out (#165). `use`, `transaction` and `health_check` take it.

- `~env` is what `Eio_main.run` gives, without `(env :> Caqti_eio.stdenv)`. kirin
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
  Kirin.Db.transaction db (fun (module C) ->
    match C.exec rename_user (name, id) with
    | Error error -> Error error
    | Ok () -> C.exec log_change id)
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
  Kirin.Db.find_req Kirin.Db.Type.(t2 string string) Kirin.Db.Type.int
    "SELECT 1 FROM pg_notify(?, ?)"

let tell db id =
  Kirin.Db.use db (fun (module C) -> C.find notify ("orders", string_of_int id))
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

(* After: with_header raises Invalid_argument on CR, LF or NUL *)
let has_line_break s = String.exists (fun c -> c = '\r' || c = '\n' || c = '\000') s

let tag name resp =
  if has_line_break name then Kirin.Response.bad_request ()
  else Kirin.Response.with_header "X-User" name resp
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
| `Stream.with_content_type value` | `Response.with_header "content-type" value` |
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
| `Kirin.compress_gzip`, `Compress.compress_gzip` | `Compress.gzip` |
| `Compress.compress algorithm text`, `Compress.algorithm`, `Compress.content_encoding_of` | `Compress.gzip text`. There is one coding, and its name is `gzip`. |
| `Kirin.compress_deflate`, `Compress.compress_deflate` | No replacement |
| `Compress.min_compress_size` | `1024`, the default of `~min_size` |
| `Compress.parse_accept_encoding value` | `Compress.accepts req` |
| `Compress.skip_compression_for content_type` | `not Media_type.(compresses default content_type)` |

What clients see:

- A compressed page has another ETag than the plain one: it ends in `-gzip`.
- A page whose handler gives it no Content-Type is not compressed any more.
- A 304 has Cache-Control, Vary, Expires and Content-Location of the page. POST, PUT
  and DELETE never get one.
- A compressed page has no `Content-Digest` and no `Repr-Digest`: the handler made them
  for other bytes.

#### Migration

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

### `Fs_compat` raises `Sys_error` in a server too

In a running server, a missing file raised `Eio.Io`, and in a test `Sys_error` (#170).
Now it is a `Sys_error` with the path and the reason in both. `mkdir_p` raises it too
when there is a file at the path, instead of `Invalid_argument`. `get_fs` is gone.

`save` writes a new file, which then takes the place of the old one. Before, it emptied
the old one and filled it again. So

- the program has to be allowed to make files in this directory,
- a file that is mounted into a container by itself cannot be saved: mount its directory,
- a hard link to the old file keeps the old text. A symbolic link stays as it is.

#### Migration

```ocaml
(* Before *)
match Kirin.Fs_compat.load path with
| text -> Some text
| exception (Eio.Io _ | Sys_error _) -> None

(* After *)
match Kirin.Fs_compat.load path with
| text -> Some text
| exception Sys_error _ -> None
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
  ...
| None -> Kirin.bad_request ()

(* After *)
match Kirin.Multipart.read req with
| Ok { fields; files } ->
  let title = List.assoc_opt "title" fields in
  let document = List.assoc_opt "document" files in
  ...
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

### Pages of `Kirin_angular` are private unless the configuration says otherwise

`Handler.default_config` said `public, max-age=3600` for every page that the engine
makes. The engine gets the cookies of the request, so a page can be for one user, and
the default is `private, no-cache` now (#170).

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
