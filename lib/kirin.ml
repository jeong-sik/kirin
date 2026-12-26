(** Kirin - OCaml 5.x Eio-native Web Framework

    Direct-style async web framework with type-safe routing,
    middleware composition, and SSR integrations.

    {[
      let () = Kirin.start ~port:8000
        @@ Kirin.logger
        @@ Kirin.router [
             Kirin.get "/" (fun _ -> Kirin.html "Hello, Kirin!");
           ]
    ]}

    For SSR adapters, import directly: [Kirin_react], [Kirin_vue], etc.
    For sub-modules, use qualified paths: [Kirin.Cookie.get], [Kirin.Websocket.upgrade], etc.
*)

(** {1 Core Types} *)

type handler = Request.t -> Response.t
type middleware = handler -> handler
type route = Router.route

(** {1 Request Helpers} *)

let param = Request.param
let rest = Request.rest
let query = Request.query
let body = Request.body
let json_body = Request.json_body
let form_body = Request.form_body
let header = Request.header

(** {1 Response Helpers} *)

let text = Response.text
let html = Response.html
let json = Response.json
let json_string = Response.json_string
let empty = Response.empty
let redirect = Response.redirect
let redirect_permanent = Response.redirect_permanent
let redirect_local = Response.redirect_local
let problem = Response.problem
let not_found = Response.not_found
let bad_request = Response.bad_request
let server_error = Response.server_error
let htmx = Response.htmx
let with_header = Response.with_header
let with_status = Response.with_status

(** {1 Response Inspection} *)

let response_body = Response.body
let response_status = Response.status_code
let response_header = Response.header

(** {1 Routing} *)

let router = Router.router
let get = Router.get
let post = Router.post
let put = Router.put
let patch = Router.patch
let delete = Router.delete
let head = Router.head
let options = Router.options
let scope = Router.scope
let through = Router.through

(** {1 Middleware} *)

let logger = Middleware.logger
let on_response = Middleware.on_response
let on_problem = Middleware.on_problem
let time_limit = Middleware.time_limit
let behind_proxies = Proxies.trust
let canonical = Proxies.canonical
let cors = Cors.allow
let security_headers = Security_headers.add
let timing = Middleware.timing
let pipeline = Middleware.pipeline

(** {1 Server} *)

let start = Server.start
let run = Server.run

(** {1 Configuration} *)

type config = Server.config
let default_config = Server.default_config
module Limits = Kirin_http.Limits

(** {1 Static Files} *)

let static = Static.static

(** {1 Cookie Shortcuts} *)

let cookie = Cookie.get
let cookies = Cookie.get_all
let set_cookie = Cookie.set
let delete_cookie = Cookie.delete
let cookie_signed = Cookie.Signed.get
let set_cookie_signed = Cookie.Signed.set
let delete_cookie_signed = Cookie.Signed.delete

(** {1 Compression} *)

let compress = Compress.middleware
let compress_gzip = Compress.compress_gzip
let compress_deflate = Compress.compress_deflate

(** {1 Rate Limiting} *)

let rate_limit ?key ~per requests =
  Ratelimit.middleware ?key (Ratelimit.create ~requests ~per)

(** {1 ETag} *)

let etag = Etag.middleware
let generate_etag = Etag.generate
let with_etag etag resp =
  Response.with_header "etag" (Etag.to_string etag) resp

(** {1 Streaming} *)

let stream = Stream.response
let stream_file = Stream.file_response
let stream_file_inline = Stream.file_inline
let save_upload = Stream.save_upload
let read_chunks = Stream.read_chunks

(** {1 Template Shortcuts} *)

type template = Template.t
type template_context = Template.context
let template_parse = Template.parse
let template_parse_exn = Template.parse_exn
let template_context_empty = Template.empty_context
let template_context = Template.context
let template_context_of = Template.context_of
let template_render = Template.render
let template_html = Template.html
let template_interpolate = Template.interpolate
let html_escape = Template.html_escape

(** {1 TLS Shortcuts} *)

let tls_config = Tls_config.make
let tls_from_pem = Tls_config.from_pem
let tls_dev = Tls_config.dev_config
let tls_validate = Tls_config.validate
let tls_error_string = Tls_config.error_to_string

(** {1 Validation} *)

let on_valid read schema handler req =
  match read schema req with
  | Ok value -> handler value req
  | Error error -> Input.response error

let validated schema = on_valid Input.json schema
let validated_query fields = on_valid Input.query fields
let validated_form fields = on_valid Input.form fields

(** {1 Modules} *)

module Json = Json
module Urlencoded = Urlencoded
module Request = Request
module Response = Response
module Problem = Problem
module Router = Router
module Middleware = Middleware
module Server = Server
module Static = Static
module Fs_compat = Fs_compat
module Time_compat = Time_compat
module Cookie = Cookie
module Signed = Signed
module Secret = Secret
module Cross_origin = Cross_origin
module Etag = Etag
module Multipart = Multipart
module Compress = Compress
module Ratelimit = Ratelimit
module Ip = Ip
module Proxies = Proxies
module Cors = Cors
module Security_headers = Security_headers
module Template = Template
module Tls_config = Tls_config
module Trace = Trace
module Stream = Stream
module Pool = Pool
module Backpressure = Backpressure
module Cache = Cache
module Jobs = Jobs
module Parallel = Parallel
module Websocket = Websocket
module Hub = Hub
module Sse = Sse
module Logger = Logger
module Cluster = Cluster
module Health = Health
module Metrics = Metrics
module Db = Db
module Migrate = Migrate
module Query = Query
module Graphql = Graphql_adapter
module Graphql_relay = Graphql_relay
module Openapi = Openapi
module Grpc = Grpc
module Mcp = Mcp_adapter
module WebRTC = Webrtc_adapter
module Secure_random = Kirin_secure_random

type webrtc_connection_state = Webrtc_adapter.connection_state =
  | New | Connecting | Connected | Disconnected | Failed | Closed
module Sync = Sync
module I18n = I18n
module Schema = Schema
module Input = Input
module Testing = Testing
