# Kirin API Reference

Complete API documentation for the Kirin OCaml web framework.

## Table of Contents

- [Core Types](#core-types)
- [Server](#server)
- [Request](#request)
- [Response](#response)
- [Router](#router)
- [Middleware](#middleware)
- [Static Files](#static-files)
- [Cookies](#cookies)
- [Templates](#templates)
- [Internationalization](#internationalization)
- [WebSocket](#websocket)
- [Server-Sent Events](#server-sent-events)
- [Multipart Forms](#multipart-forms)
- [Compression](#compression)
- [Rate Limiting](#rate-limiting)
- [ETag](#etag)
- [React Integration](#react-integration)

---

## Core Types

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

Start the HTTP server.

```ocaml
val start : ?port:int -> handler -> unit
```

**Parameters:**
- `?port` - Port number (default: 8000)
- `handler` - Request handler (typically a router)

**Example:**
```ocaml
let () = Kirin.start ~port:3000
  @@ Kirin.logger
  @@ Kirin.router [...]
```

### `Kirin.run`

Run server with custom configuration.

```ocaml
val run : ?config:config -> sw:Eio.Switch.t -> env:Eio_main.stdenv -> handler -> unit
```

### Configuration Types

```ocaml
type config = {
  port : int;      (* Default: 8000 *)
  host : string;   (* Default: "0.0.0.0" *)
  backlog : int;   (* Default: 128 *)
}

val default_config : config
```

---

## Request

### Request Type

```ocaml
module Request : sig
  type t = {
    meth : Http.Method.t;
    uri : Uri.t;
    headers : Http.Header.t;
    body : string;
    params : (string * string) list;
    raw : Http.Request.t;
  }
end
```

### Path Parameters

```ocaml
(** Get path parameter, raises if not found *)
val param : string -> Request.t -> string

(** Get optional path parameter *)
val param_opt : string -> Request.t -> string option
```

**Example:**
```ocaml
Kirin.get "/users/:id" (fun req ->
  let id = Kirin.param "id" req in
  let name = Kirin.param_opt "name" req in
  (* ... *))
```

### Query Parameters

```ocaml
(** Get query parameter, raises if not found *)
val query : string -> Request.t -> string

(** Get optional query parameter *)
val query_opt : string -> Request.t -> string option
```

**Example:**
```ocaml
(* GET /search?q=hello&limit=10 *)
let q = Kirin.query "q" req         (* "hello" *)
let limit = Kirin.query_opt "limit" req  (* Some "10" *)
```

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

### Body

```ocaml
(** Get raw body as string *)
val body : Request.t -> string

(** Parse body as JSON *)
val json_body : Request.t -> (Yojson.Safe.t, [`Json_parse_error of string]) result

(** Parse body as form data *)
val form_body : Request.t -> (string * string list) list
```

**Example:**
```ocaml
let raw = Kirin.body req

match Kirin.json_body req with
| Ok json -> (* ... *)
| Error (`Json_parse_error msg) -> Kirin.bad_request ()

let form = Kirin.form_body req
let email = List.assoc "email" form |> List.hd
```

---

## Response

### Response Type

```ocaml
module Response : sig
  type t = {
    status : Http.Status.t;
    headers : Http.Header.t;
    body : string;
  }
end
```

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
Kirin.empty `No_content
```

### Error Responses

```ocaml
(** 404 Not Found *)
val not_found : ?body:string -> unit -> Response.t

(** 400 Bad Request *)
val bad_request : ?body:string -> unit -> Response.t

(** 500 Internal Server Error *)
val server_error : ?body:string -> unit -> Response.t
```

### Redirects

```ocaml
(** Redirect (302 Found) *)
val redirect : ?status:Http.Status.t -> string -> Response.t

(** Permanent redirect (301 Moved Permanently) *)
val redirect_permanent : string -> Response.t
```

**Example:**
```ocaml
Kirin.redirect "/dashboard"
Kirin.redirect ~status:`See_other "/login"
Kirin.redirect_permanent "/new-url"
```

### Response Modifiers

```ocaml
(** Add header to response *)
val with_header : string -> string -> Response.t -> Response.t

(** Set response status *)
val with_status : Http.Status.t -> Response.t -> Response.t
```

**Example:**
```ocaml
Kirin.json data
|> Kirin.with_header "X-Request-ID" "abc123"
|> Kirin.with_status `Created
```

### HTMX Support

```ocaml
(** HTMX-specific response with swap headers *)
val htmx : ?status:Http.Status.t -> ?target:string -> ?swap:string -> string -> Response.t
```

**Example:**
```ocaml
Kirin.htmx ~target:"#content" ~swap:"innerHTML" "<p>Updated!</p>"
(* Sets HX-Retarget and HX-Reswap headers *)
```

### Response Inspection

```ocaml
(** Get response body *)
val response_body : Response.t -> string

(** Get response status code *)
val response_status : Response.t -> int

(** Get response header *)
val response_header : string -> Response.t -> string option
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

### Router

```ocaml
(** Create router from routes *)
val router : route list -> handler

(** Dispatch request to routes *)
val dispatch : route list -> Request.t -> Response.t
```

### Scoped Routes

```ocaml
(** Create scoped routes with prefix and middlewares *)
val scope : string -> middleware list -> route list -> route list
```

**Example:**
```ocaml
let api_routes = Kirin.scope "/api/v1" [auth_middleware; json_middleware] [
  Kirin.get "/users" list_users;
  Kirin.get "/users/:id" get_user;
  Kirin.post "/users" create_user;
]

let routes = Kirin.router (
  [Kirin.get "/" home] @ api_routes
)
```

### Route Patterns

| Pattern | Example | Matches |
|---------|---------|---------|
| Static | `/users` | Exact match |
| Param | `/users/:id` | `/users/123`, `/users/abc` |
| Multi-param | `/users/:id/posts/:pid` | `/users/1/posts/5` |
| Wildcard | `/files/*` | `/files/any/path/here` |

---

## Middleware

### Built-in Middleware

```ocaml
(** Logger - logs requests and responses *)
val logger : middleware

(** Timing - adds X-Response-Time header *)
val timing : middleware

(** CORS - Cross-Origin Resource Sharing *)
val cors : ?config:cors_config -> unit -> middleware

(** Error catcher *)
val catch : (exn -> Request.t -> Response.t) -> middleware

(** Compose middlewares into pipeline *)
val pipeline : middleware list -> middleware
```

### CORS Configuration

```ocaml
type cors_config = {
  origins : string list;      (* Allowed origins, ["*"] for any *)
  methods : string list;      (* Allowed HTTP methods *)
  headers : string list;      (* Allowed headers *)
  credentials : bool;         (* Allow credentials *)
  max_age : int option;       (* Preflight cache duration *)
}

val default_cors_config : cors_config
```

**Example:**
```ocaml
let cors_config = {
  Kirin.default_cors_config with
  origins = ["https://example.com"];
  credentials = true;
}

let () = Kirin.start ~port:8000
  @@ Kirin.cors ~config:cors_config ()
  @@ routes
```

### Custom Middleware

```ocaml
let my_middleware : Kirin.middleware = fun handler req ->
  (* Before handler *)
  let resp = handler req in
  (* After handler *)
  resp
```

**Example - Authentication:**
```ocaml
let auth_required : Kirin.middleware = fun handler req ->
  match Kirin.header "Authorization" req with
  | Some token when verify_token token -> handler req
  | _ -> Kirin.Response.make ~status:`Unauthorized "Unauthorized"
```

**Example - Request Logging:**
```ocaml
let log_requests : Kirin.middleware = fun handler req ->
  let start = Unix.gettimeofday () in
  let resp = handler req in
  let elapsed = Unix.gettimeofday () -. start in
  Printf.eprintf "%s %s %.3fms\n"
    (Http.Method.to_string (Request.meth req))
    (Request.path req)
    (elapsed *. 1000.0);
  resp
```

---

## Static Files

```ocaml
(** Static file middleware *)
val static : string -> dir:string -> middleware
```

**Parameters:**
- `string` - URL prefix (e.g., "/assets")
- `~dir` - Local directory path (e.g., "./public")

**Example:**
```ocaml
let () = Kirin.start ~port:8000
  @@ Kirin.static "/assets" ~dir:"./public"
  @@ Kirin.static "/uploads" ~dir:"./uploads"
  @@ routes

(* GET /assets/css/style.css -> ./public/css/style.css *)
(* GET /uploads/image.png -> ./uploads/image.png *)
```

**Features:**
- Automatic MIME type detection
- Directory index (serves `index.html` for directories)
- Cache headers (`Cache-Control: public, max-age=3600`)
- Security: Prevents directory traversal attacks
- HEAD request support

---

## Cookies

### Reading Cookies

```ocaml
(** Get cookie value *)
val cookie : string -> Request.t -> string option

(** Get all cookies *)
val cookies : Request.t -> (string * string) list

(** Get signed cookie (HMAC-verified) *)
val cookie_signed : string -> Request.t -> string option
```

### Setting Cookies

```ocaml
(** Set cookie on response *)
val set_cookie : ?attrs:Cookie.attributes -> string -> string -> Response.t -> Response.t

(** Delete cookie *)
val delete_cookie : ?path:string -> string -> Response.t -> Response.t

(** Set signed cookie *)
val set_cookie_signed : ?attrs:Cookie.attributes -> string -> string -> Response.t -> Response.t

(** Set cookie signing secret (call at startup) *)
val set_cookie_secret : string -> unit
```

### Cookie Attributes

```ocaml
type attributes = {
  max_age : int option;
  expires : string option;
  domain : string option;
  path : string option;           (* Default: "/" *)
  secure : bool;                  (* Default: false *)
  http_only : bool;               (* Default: true *)
  same_site : [`Strict | `Lax | `None] option;  (* Default: `Lax *)
}
```

**Example:**
```ocaml
(* Set secret at startup *)
let () = Kirin.set_cookie_secret "your-32-character-minimum-secret"

let login_handler req =
  let user_id = authenticate req in
  Kirin.html "Welcome!"
  |> Kirin.set_cookie_signed "session" user_id
  |> Kirin.set_cookie "preferences" "dark_mode"

let logout_handler _req =
  Kirin.redirect "/"
  |> Kirin.delete_cookie "session"

let protected_handler req =
  match Kirin.cookie_signed "session" req with
  | Some user_id -> serve_content user_id
  | None -> Kirin.redirect "/login"
```

---

## Templates

A template is parsed once, when the program starts, and rendered for every
request.

### Parsing

```ocaml
type template = Template.t

(** The template, or the first mistake in the text *)
val template_parse : string -> (template, Template.error) result

(** The same for a template in the program text. Raises [Invalid_argument] *)
val template_parse_exn : string -> template
```

```ocaml
(* In Kirin.Template *)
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
  match Kirin.template_parse "{{#if admin}}<a href=/admin>Admin</a>" with
  | Ok _ -> ()
  | Error e -> prerr_endline (Kirin.Template.error_to_string e)
  (* line 1, column 1: {{#if admin}} has no {{/if admin}} *)
```

### Context

```ocaml
(** Template context type *)
type template_context = Yojson.Safe.t

(** Empty context *)
val template_context_empty : template_context

(** Create context from string pairs *)
val template_context : (string * string) list -> template_context

(** Create context with various types *)
val template_context_of : (string * Yojson.Safe.t) list -> template_context
```

### Rendering

```ocaml
(* In Kirin.Template: the template for {{> name}}. None prints nothing *)
type partials = string -> t option
```

```ocaml
(** Render template with context *)
val template_render : ?partials:Template.partials -> template_context -> template -> string

(** Render template to HTML response *)
val template_html : ?partials:Template.partials -> template_context -> template -> Response.t

(** Replace {{name}} in plain text; no parsing and no escaping *)
val template_interpolate : string -> (string * string) list -> string

(** HTML escape string *)
val html_escape : string -> string
```

`template_interpolate` reads the text once and never looks into the values. A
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
- Every other text between two braces is a mistake that `template_parse`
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
let page = Kirin.template_parse_exn {|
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
  Kirin.template_html
    (Kirin.template_context_of [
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
a page, print a translation with `{{name}}` in a template or with
`Kirin.html_escape`.

A `{{` that belongs to no placeholder, as in `Hello {{name}`, is a mistake of
the author. `add_translations` and `add_plural` raise `Invalid_argument` for it,
and a file with it does not load. Other braces are plain text: `{name}`, `}}`.
To show two opening braces, take them from a value.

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
  |> Kirin.with_header "vary" "Accept-Language"
```

### Plural Forms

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
  | Duplicate_key of key
  | Plural_without_other of key
  | Not_a_plural_form of key
  | No_plural_rule of key
  | No_translation_file  (* nothing in the directory ends in .json *)

val load_error_to_string : load_error -> string
```

**Example:**
```ocaml
let texts () =
  match I18n.load_directory ~path:"locales" (I18n.create ()) with
  | Ok catalogue -> catalogue
  | Error error -> failwith (I18n.load_error_to_string error)
  (* locales/ko.json: "items" has plural forms, but not "other" *)
```

### The Locale of a Request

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

```ocaml
let page req =
  let header = Option.value (Kirin.header "accept-language" req) ~default:"" in
  let locale = I18n.detect_locale catalogue header in
  let t = I18n.translator catalogue ~locale in
  Kirin.html
    (Printf.sprintf "<html lang=%S><p>%s</p></html>" locale
       (Kirin.html_escape (t "greeting" ~args:[ ("name", "Mina") ] ())))
  |> Kirin.with_header "vary" "Accept-Language"
```

### Numbers, Money and Dates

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

### Types

```ocaml
(** WebSocket opcodes *)
type ws_opcode =
  | Continuation
  | Text
  | Binary
  | Close
  | Ping
  | Pong

(** WebSocket frame *)
type ws_frame = {
  fin : bool;
  opcode : ws_opcode;
  payload : string;
}

(** Close codes *)
type ws_close_code =
  | Normal
  | GoingAway
  | ProtocolError
  | UnsupportedData
  | InvalidPayload
  | PolicyViolation
  | MessageTooBig
  | InternalError
```

### Detection and Upgrade

```ocaml
(** Check if request is WebSocket upgrade *)
val is_websocket_upgrade : Request.t -> bool

(** Create upgrade response *)
val websocket_upgrade : Request.t -> (Response.t, string) result

(** WebSocket middleware *)
val websocket : path:string -> handler:Websocket.handler -> middleware
```

### Frame Creation

```ocaml
(** Create text frame *)
val ws_text : ?fin:bool -> string -> ws_frame

(** Create binary frame *)
val ws_binary : ?fin:bool -> string -> ws_frame

(** Create ping frame *)
val ws_ping : ?payload:string -> unit -> ws_frame

(** Create pong frame *)
val ws_pong : payload:string -> ws_frame

(** Create close frame *)
val ws_close : ?code:ws_close_code -> ?reason:string -> unit -> ws_frame
```

### Frame Encoding/Decoding

```ocaml
(** Encode frame for sending *)
val ws_encode : ws_frame -> string

(** Decode received frame *)
val ws_decode : string -> (ws_frame * int, string) result
```

### WebSocket Handler

```ocaml
type handler = {
  on_open : unit -> unit;
  on_message : frame -> frame option;
  on_close : close_code option -> string -> unit;
  on_error : string -> unit;
}

val ws_echo_handler : handler  (* Default echo handler *)
```

**Example:**
```ocaml
let chat_handler = {
  Kirin.Websocket.on_open = (fun () ->
    print_endline "New connection");
  on_message = (fun frame ->
    match frame.opcode with
    | Kirin.Text ->
      broadcast_message frame.payload;
      None  (* Don't echo back *)
    | Kirin.Ping ->
      Some (Kirin.ws_pong ~payload:frame.payload)
    | _ -> None);
  on_close = (fun _ reason ->
    print_endline ("Disconnected: " ^ reason));
  on_error = (fun msg ->
    print_endline ("Error: " ^ msg));
}
```

---

## Server-Sent Events

### Event Type

```ocaml
type sse_event = {
  event : string option;  (* Event type *)
  data : string;          (* Event data *)
  id : string option;     (* Event ID *)
  retry : int option;     (* Reconnect interval (ms) *)
}
```

### Event Creation

```ocaml
(** Simple data event *)
val sse_data : string -> sse_event

(** Event with type *)
val sse_event : event_type:string -> string -> sse_event

(** Add ID *)
val sse_with_id : string -> sse_event -> sse_event

(** Add retry interval *)
val sse_with_retry : int -> sse_event -> sse_event

(** Encode event to SSE format *)
val sse_encode : sse_event -> string

(** Keep-alive ping *)
val sse_ping : unit -> string

(** Get Last-Event-ID header *)
val sse_last_id : Request.t -> string option
```

### Response

```ocaml
(** Create SSE response with events *)
val sse_response : sse_event list -> Response.t

(** SSE middleware *)
val sse : path:string -> on_events:(unit -> sse_event list) -> middleware
```

**Example:**
```ocaml
let notifications_handler _req =
  let events = [
    Kirin.sse_data "Connected to notifications";
    Kirin.sse_event ~event_type:"notification" "You have 3 new messages"
    |> Kirin.sse_with_id "notif-001"
    |> Kirin.sse_with_retry 3000;
  ] in
  Kirin.sse_response events

(* Or use middleware *)
let () = Kirin.start ~port:8000
  @@ Kirin.sse ~path:"/notifications" ~on_events:get_notifications
  @@ routes
```

**Client JavaScript:**
```javascript
const events = new EventSource('/notifications');

events.onmessage = (e) => console.log('Message:', e.data);
events.addEventListener('notification', (e) => {
  console.log('Notification:', e.data);
  console.log('ID:', e.lastEventId);
});
events.onerror = () => console.log('Connection lost, reconnecting...');
```

---

## Multipart Forms

### Types

```ocaml
type part = {
  name : string;
  filename : string option;
  content_type : string option;
  content : string;
}

type t = { parts : part list }
```

### Parsing

```ocaml
(** Parse multipart from request *)
val multipart : Request.t -> t option

(** Get field value *)
val multipart_field : string -> t -> string option

(** Get uploaded file *)
val multipart_file : string -> t -> part option

(** Get all files *)
val multipart_files : t -> part list

(** Get all fields (non-file parts) *)
val multipart_fields : t -> (string * string) list
```

**Example:**
```ocaml
let upload_handler req =
  match Kirin.multipart req with
  | Some form ->
    let title = Kirin.multipart_field "title" form in
    let files = Kirin.multipart_files form in
    List.iter (fun file ->
      Printf.printf "File: %s (%d bytes)\n"
        (Option.value ~default:"unnamed" file.filename)
        (String.length file.content);
      (* Save file... *)
    ) files;
    Kirin.json (`Assoc [
      ("title", `String (Option.value ~default:"" title));
      ("files", `Int (List.length files));
    ])
  | None ->
    Kirin.bad_request ~body:"Expected multipart form data" ()
```

**HTML Form:**
```html
<form action="/upload" method="POST" enctype="multipart/form-data">
  <input type="text" name="title">
  <input type="file" name="document">
  <button type="submit">Upload</button>
</form>
```

---

## Compression

```ocaml
(** Compression middleware (gzip/deflate) *)
val compress : middleware

(** Compress string using gzip *)
val compress_gzip : string -> string

(** Compress string using deflate *)
val compress_deflate : string -> string
```

**Features:**
- Automatic Accept-Encoding detection
- Skips already-compressed content (images, video, etc.)
- Only compresses when it reduces size
- Adds `Content-Encoding` and `Vary` headers

**Example:**
```ocaml
let () = Kirin.start ~port:8000
  @@ Kirin.compress  (* Add before routes for response compression *)
  @@ routes
```

---

## Rate Limiting

### Configuration

```ocaml
type rate_limit_config = {
  requests_per_second : float;
  burst_size : int;
}

val default_rate_limit_config : rate_limit_config
(* { requests_per_second = 10.0; burst_size = 20 } *)
```

### Middleware

```ocaml
(** Rate limiting middleware *)
val rate_limit : ?config:rate_limit_config -> ?get_key:(Request.t -> string) -> middleware
```

**Parameters:**
- `?config` - Rate limit configuration
- `?get_key` - Function to extract client identifier (default: `Ratelimit.get_client_id`, the connection's peer IP address). Behind `n` proxies that append to `X-Forwarded-For`, pass `~get_key:(Kirin.Ratelimit.get_client_id ~proxy_hops:n)`

**Example:**
```ocaml
let strict_limit = {
  Kirin.requests_per_second = 1.0;
  burst_size = 5;
}

let () = Kirin.start ~port:8000
  @@ Kirin.rate_limit ~config:strict_limit
  @@ routes
```

**Response Headers:**
- `X-RateLimit-Limit` - Maximum requests
- `X-RateLimit-Remaining` - Remaining requests
- `X-RateLimit-Reset` - Seconds until reset
- `Retry-After` - Seconds to wait (on 429)

---

## ETag

```ocaml
(** ETag type *)
type t =
  | Strong of string
  | Weak of string

(** ETag middleware *)
val etag : middleware

(** Generate ETag from content *)
val generate_etag : ?weak:bool -> string -> Etag.t

(** Add ETag header to response *)
val with_etag : Etag.t -> Response.t -> Response.t
```

**Example:**
```ocaml
let () = Kirin.start ~port:8000
  @@ Kirin.etag  (* Automatic ETag generation and 304 responses *)
  @@ routes
```

**Features:**
- Automatic ETag generation using MD5
- If-None-Match handling (304 Not Modified)
- Strong and weak ETag support

---

## Internal Modules

For advanced use cases, internal modules are exposed:

```ocaml
module Request = Request
module Response = Response
module Router = Router
module Middleware = Middleware
module Static = Static
module Cookie = Cookie
module Etag = Etag
module Multipart = Multipart
module Compress = Compress
module Ratelimit = Ratelimit
module Websocket = Websocket
module Sse = Sse
module Template = Template
```

**Example:**
```ocaml
(* Direct access to internal functions *)
let mime = Kirin.Static.get_mime_type "file.json"
let safe = Kirin.Static.is_safe_path "../etc/passwd"
let etag = Kirin.Etag.generate "content"
```

---

## High-Performance Modules

### Streaming

Large data handling without memory overflow. Process data incrementally using chunks.

```ocaml
(** Chunk for streaming *)
type chunk =
  | Data of string
  | End

(** Streaming source - lazy sequence of chunks *)
type source = unit -> chunk

(** Streaming sink - consumes chunks *)
type 'a sink = chunk -> 'a

(** Streaming transform - modifies chunks *)
type transform = chunk -> chunk
```

#### File Streaming

```ocaml
(** Stream from file *)
val file_source : string -> source

(** Stream to file *)
val file_sink : string -> unit sink

(** Copy file using streaming *)
val copy_file : src:string -> dst:string -> unit
```

#### Transformations

```ocaml
(** Map over chunks *)
val map : (string -> string) -> transform

(** Filter chunks *)
val filter : (string -> bool) -> transform

(** Take n bytes *)
val take : int -> transform

(** Drop n bytes *)
val drop : int -> transform

(** Compose transforms *)
val ( >> ) : transform -> transform -> transform
```

**Example:**
```ocaml
(* Process large CSV file line by line *)
let uppercase_lines =
  Kirin.Streaming.file_source "input.csv"
  |> Kirin.Streaming.lines
  |> Kirin.Streaming.map String.uppercase_ascii
  |> Kirin.Streaming.to_sink (Kirin.Streaming.file_sink "output.csv")

(* Streaming HTTP response *)
let stream_handler _req =
  let source = Kirin.Streaming.file_source "large_file.bin" in
  Kirin.Streaming.stream_response source
```

---

### Pool

Generic connection pooling with health checks and automatic resource management.

```ocaml
(** Pool configuration *)
type config = {
  min_size : int;           (** Minimum connections to keep (default: 1) *)
  max_size : int;           (** Maximum connections allowed (default: 10) *)
  idle_timeout : float;     (** Seconds before idle connection is closed (default: 300.0) *)
  max_wait_time : float;    (** Max seconds to wait for connection (default: 30.0) *)
  health_check_interval : float;  (** Seconds between health checks (default: 60.0) *)
}

(** Pool statistics *)
type stats = {
  total_connections : int;
  active_connections : int;
  idle_connections : int;
  waiting_requests : int;
  total_acquisitions : int;
  total_timeouts : int;
  total_errors : int;
}

(** Pool type *)
type 'a t
```

#### Pool Operations

```ocaml
(** Create pool with labeled arguments *)
val create :
  ?min_size:int ->
  ?max_size:int ->
  ?idle_timeout:float ->
  ?max_wait_time:float ->
  ?health_check_interval:float ->
  ~create:(unit -> 'a) ->
  ~destroy:('a -> unit) ->
  ?validate:('a -> bool) ->
  unit -> 'a t

(** Use resource with automatic release *)
val use : 'a t -> ('a -> 'b) -> 'b

(** Get pool statistics *)
val stats : 'a t -> stats

(** Drain and shutdown pool *)
val drain : 'a t -> unit
```

**Example:**
```ocaml
(* Database connection pool *)
let db_pool = Kirin.Pool.create
  ~max_size:10
  ~create:(fun () -> Db.connect ~host:"localhost" ~db:"myapp")
  ~destroy:Db.close
  ~validate:Db.ping
  ()

let query_handler req =
  Kirin.Pool.use db_pool (fun conn ->
    let results = Db.query conn "SELECT * FROM users" in
    Kirin.json (users_to_json results)
  )
```

---

### Backpressure

Flow control to prevent fast producers from overwhelming slow consumers.

```ocaml
(** Backpressure strategy *)
type strategy =
  | Block        (** Block producer until consumer catches up *)
  | Drop_oldest  (** Drop oldest items when buffer full *)
  | Drop_newest  (** Drop newest items when buffer full *)
  | Error        (** Raise exception when buffer full *)
```

#### Buffer

```ocaml
(** Bounded buffer with backpressure *)
module Buffer : sig
  type 'a t

  val create : ?strategy:strategy -> capacity:int -> unit -> 'a t
  val push : 'a t -> 'a -> bool  (** Returns false if dropped *)
  val pop : 'a t -> 'a option
  val size : 'a t -> int
  val is_full : 'a t -> bool
end
```

#### Channel

```ocaml
(** Async channel with backpressure *)
module Channel : sig
  type 'a t

  val create : ?capacity:int -> unit -> 'a t
  val send : 'a t -> 'a -> unit
  val receive : 'a t -> 'a
  val try_receive : 'a t -> 'a option
  val close : 'a t -> unit
end
```

#### Rate Limiter

```ocaml
(** Token bucket rate limiter *)
module RateLimiter : sig
  type t

  val create : ?rate:float -> ?burst:int -> unit -> t
  val acquire : t -> unit     (** Block until token available *)
  val try_acquire : t -> bool (** Non-blocking, returns false if no token *)
  val acquire_n : t -> int -> unit
end
```

**Example:**
```ocaml
(* Rate-limited API calls *)
let api_limiter = Kirin.Backpressure.RateLimiter.create
  ~rate:10.0  (* 10 requests/second *)
  ~burst:20   (* Allow burst of 20 *)
  ()

let api_handler req =
  if Kirin.Backpressure.RateLimiter.try_acquire api_limiter then
    process_request req
  else
    Kirin.Response.make ~status:`Too_many_requests "Rate limited"

(* Bounded work queue *)
let work_buffer = Kirin.Backpressure.Buffer.create
  ~strategy:Drop_oldest ~capacity:1000 ()

let submit_work item =
  if not (Kirin.Backpressure.Buffer.push work_buffer item) then
    Printf.eprintf "Work dropped due to backpressure\n"
```

---

### Cache

LRU (Least Recently Used) cache with optional TTL support.

```ocaml
(** Cache type *)
type ('k, 'v) t

(** Cache configuration *)
type config = {
  max_size : int;        (** Maximum entries *)
  default_ttl : float option;  (** Default TTL in seconds *)
}
```

#### Operations

```ocaml
(** Create cache *)
val create : ?config:config -> unit -> ('k, 'v) t

(** Get value *)
val get : ('k, 'v) t -> 'k -> 'v option

(** Set value with optional TTL *)
val set : ?ttl:float -> ('k, 'v) t -> 'k -> 'v -> unit

(** Get or compute and cache *)
val get_or_set : ?ttl:float -> ('k, 'v) t -> 'k -> (unit -> 'v) -> 'v

(** Remove value *)
val remove : ('k, 'v) t -> 'k -> unit

(** Clear all entries *)
val clear : ('k, 'v) t -> unit

(** Cache statistics *)
val stats : ('k, 'v) t -> stats
```

**Example:**
```ocaml
(* User cache with 5-minute TTL *)
let user_cache = Kirin.Cache.create ~config:{
  max_size = 10000;
  default_ttl = Some 300.0;  (* 5 minutes *)
} ()

let get_user id =
  Kirin.Cache.get_or_set user_cache id (fun () ->
    Db.fetch_user id  (* Only called on cache miss *)
  )

(* Response memoization *)
let expensive_handler req =
  let cache_key = Kirin.Request.path req in
  Kirin.Cache.get_or_set ~ttl:60.0 response_cache cache_key (fun () ->
    compute_expensive_response req
  )
```

---

### Jobs

Background job queue with priority levels and retry support.

```ocaml
(** Job priority *)
type priority =
  | Critical  (** Highest priority *)
  | High
  | Normal
  | Low       (** Lowest priority *)

(** Job status *)
type 'a status =
  | Pending
  | Running
  | Completed of 'a
  | Failed of exn
```

#### Queue Operations

```ocaml
(** Create job queue *)
val create : ?workers:int -> ?max_queue_size:int -> unit -> 'a t

(** Start processing jobs *)
val start : 'a t -> unit

(** Stop processing *)
val stop : 'a t -> unit

(** Submit job *)
val submit : ?priority:priority -> ?max_retries:int -> 'a t -> (unit -> 'a) -> job_id

(** Get job status *)
val status : 'a t -> job_id -> 'a status

(** Wait for job completion *)
val wait : 'a t -> job_id -> 'a status

(** Cancel pending job *)
val cancel : 'a t -> job_id -> bool

(** Queue statistics *)
val stats : 'a t -> stats
```

**Example:**
```ocaml
(* Email sending queue *)
let email_queue = Kirin.Jobs.create ~workers:4 ()
let () = Kirin.Jobs.start email_queue

let send_welcome_email user =
  let job_id = Kirin.Jobs.submit ~priority:High email_queue (fun () ->
    Email.send ~to_:user.email ~subject:"Welcome!" ~body:"..."
  ) in
  Printf.printf "Email job queued: %s\n" job_id

(* Async job with status check *)
let export_handler req =
  let job_id = Kirin.Jobs.submit ~priority:Low export_queue (fun () ->
    generate_large_report ()
  ) in
  Kirin.json (`Assoc [("job_id", `String job_id); ("status", `String "pending")])

let status_handler req =
  let job_id = Kirin.query "id" req in
  match Kirin.Jobs.status export_queue job_id with
  | Completed url -> Kirin.json (`Assoc [("status", `String "done"); ("url", `String url)])
  | Running -> Kirin.json (`Assoc [("status", `String "processing")])
  | Pending -> Kirin.json (`Assoc [("status", `String "queued")])
  | Failed exn -> Kirin.json (`Assoc [("status", `String "failed"); ("error", `String (Printexc.to_string exn))])
```

---

### Parallel

OCaml 5 Domain-based parallel computation for CPU-bound tasks.
True parallelism without GIL limitations.

```ocaml
(** Get recommended domain count based on CPUs *)
val recommended_domains : unit -> int
```

#### Parallel Collections

```ocaml
(** Parallel map *)
val map : ?domains:int -> ('a -> 'b) -> 'a list -> 'b list

(** Parallel iter *)
val iter : ?domains:int -> ('a -> unit) -> 'a list -> unit

(** Parallel filter *)
val filter : ?domains:int -> ('a -> bool) -> 'a list -> 'a list

(** Parallel reduce *)
val reduce : ?domains:int -> ('a -> 'a -> 'a) -> 'a -> 'a list -> 'a

(** Parallel map with index *)
val mapi : ?domains:int -> (int -> 'a -> 'b) -> 'a list -> 'b list
```

#### Fork-Join

```ocaml
(** Run two computations in parallel *)
val both : (unit -> 'a) -> (unit -> 'b) -> 'a * 'b

(** Run three computations in parallel *)
val triple : (unit -> 'a) -> (unit -> 'b) -> (unit -> 'c) -> 'a * 'b * 'c

(** Run all computations in parallel *)
val all : (unit -> 'a) list -> 'a list
```

#### Domain Pool

```ocaml
module Pool : sig
  type t

  val create : ?size:int -> unit -> t
  val map : t -> ('a -> 'b) -> 'a list -> 'b list
  val shutdown : t -> unit
end
```

**Example:**
```ocaml
(* Parallel image processing *)
let process_images images =
  Kirin.Parallel.map ~domains:8 process_single_image images

(* Parallel aggregation *)
let total = Kirin.Parallel.reduce ~domains:4 (+) 0 numbers

(* Fork-join for independent computations *)
let (user_data, order_data) = Kirin.Parallel.both
  (fun () -> fetch_user_data user_id)
  (fun () -> fetch_order_data user_id)

(* Chunked processing for fine-grained work *)
let results = Kirin.Parallel.map_chunked ~chunk_size:100 ~domains:4
  tiny_computation huge_list
```

---

## Performance Tips

### Streaming for Large Data
```ocaml
(* BAD: Loads entire file into memory *)
let content = In_channel.read_all "huge.csv"

(* GOOD: Stream processing *)
Kirin.Streaming.file_source "huge.csv"
|> Kirin.Streaming.lines
|> Kirin.Streaming.fold process_line initial
```

### Connection Pooling
```ocaml
(* BAD: New connection per request *)
let handler req =
  let conn = Db.connect () in
  let result = Db.query conn "..." in
  Db.close conn;
  result

(* GOOD: Use connection pool *)
let handler req =
  Kirin.Pool.with_resource db_pool (fun conn ->
    Db.query conn "..."
  )
```

### Caching Hot Data
```ocaml
(* Use get_or_set for transparent memoization *)
let get_config key =
  Kirin.Cache.get_or_set config_cache key (fun () ->
    load_config_from_db key
  )
```

### Parallel for CPU-Bound Work
```ocaml
(* Use Parallel for CPU-intensive operations *)
let results = Kirin.Parallel.map ~domains:8 expensive_computation items

(* Use Jobs for I/O-bound background work *)
Kirin.Jobs.submit queue (fun () -> send_email user)
```

---

## React Integration

The `Kirin_react` module provides three levels of React integration.

### Level 1: Static Serving

Serve Vite build output with SPA fallback.

```ocaml
open Kirin_react

let () =
  let routes = Vite.static_routes () @ [
    Kirin.get "/api/users" api_users;
  ] in
  Kirin.start ~port:3000 @@ Kirin.router routes
```

### Level 2: Hydration

Server HTML shell with `__INITIAL_DATA__` for SEO.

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

```ocaml
module Meta : sig
  val title : string -> string
  val description : string -> string
  val og : name:string -> content:string -> string
  val twitter : name:string -> content:string -> string
  val canonical : string -> string
end
```

### SSR Configuration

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

val stats : Ssr.t -> stats
```

### Streaming SSR

```ocaml
module Streaming : sig
  module SSE : sig
    val response : engine:Ssr.t -> url:string -> ?props:Yojson.Safe.t -> unit -> Kirin.Response.t
  end
end
```
